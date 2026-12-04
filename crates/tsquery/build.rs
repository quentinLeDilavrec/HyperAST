//! Checks, at build time, that the `repr(C)` mirrors in `src/ffi_extra.rs` and `src/utils.rs`
//! have the same layout as the *private* C structs of the tree-sitter we link against.
//!
//! How it works, nothing here is hand-computed:
//! 1. Locate tree-sitter's C sources (`DEP_TREE_SITTER_INCLUDE` is set by its `links` build script).
//! 2. From the declarative tables below, derive a list of [`Fact`]s: a C expression to measure
//!    (`sizeof`, `offsetof`, ...) paired with the rust expression that must evaluate to the same value.
//! 3. Fill a C template that `#include`s the real `query.c` and stores all the C expressions in a global array.
//!    For each bit-field of `QueryStep`, it also defines a struct where only that flag is set.
//! 4. Compile it to an object file (never linked) with the same compiler/target as the Rust code,
//!    and read the array and structs back from the object file with the `object` crate.
//!    (so no need to run anything, it works when cross-compiling)
//! 5. Emit `$OUT_DIR/c_layout.rs`, a bunch of `const` assertions, one per fact.
//!    It is `include!`d by `ffi_extra.rs`.
//!
//! The only things written by hand here are the lists of *names* of mirrored structs and fields.
//! If C and Rust disagree, the build fails with a message naming the offending field.
//! If a field is renamed/removed in C, the C compiler fails and the build fails too.
//!
//! Limitations: fields *added* to C structs are not detected (unless they change `sizeof`),
//! and the meaning of fields is not checked (see the tests in `src/ffi_extra.rs` for that).

use std::fmt::Write as _;
use std::path::PathBuf;
use std::{env, fs};

use object::{Object, ObjectSection, ObjectSymbol};

// ---------------------------------------------------------------------------------------------
// What to check, edit this when the mirrors change
// ---------------------------------------------------------------------------------------------

/// A C struct and its rust mirror.
struct Mirror {
    /// C type, as named in tree-sitter's sources
    c: &'static str,
    /// rust type, as seen from `ffi_extra.rs`
    rust: &'static str,
    /// (C field, rust field)
    fields: &'static [(&'static str, &'static str)],
}

/// Declares [`Mirror`]s, `c_field` or `c_field: rust_field` when the names differ.
///
/// NOTE bit-fields cannot be listed here, see [`STEP_FLAGS`].
macro_rules! mirrors {
    ($(
        $c:ident => $rust:ty { $( $c_field:ident $(: $rust_field:ident)? ),* $(,)? }
    ),* $(,)?) => {
        &[$(
            Mirror {
                c: stringify!($c),
                rust: stringify!($rust),
                fields: &[$( (stringify!($c_field), mirrors!(@rust $c_field $($rust_field)?)) ),*],
            }
        ),*]
    };
    (@rust $c_field:ident) => { stringify!($c_field) };
    (@rust $c_field:ident $rust_field:ident) => { stringify!($rust_field) };
}

const MIRRORS: &[Mirror] = mirrors! {
    // `Array(T)`, the same for all T
    ProbeArray => super::utils::Array<u8> { contents, size, capacity },
    Slice => super::utils::Slice { offset, length },
    SymbolTable => super::utils::SymbolTable { characters, slices },
    QueryStep => TSQueryStep {
        symbol,
        supertype_symbol,
        field,
        capture_ids,
        depth,
        alternative_index,
        negated_field_list_id,
    },
    PatternEntry => TSPatternEntry { step_index, pattern_index, is_rooted },
    QueryPattern => QueryPattern { steps, predicate_steps, start_byte, end_byte, is_non_local },
    StepOffset => TSStepOffset { byte_offset, step_index },
    // public (api.h), but we do not control the bindings
    TSQueryPredicateStep => ffi::TSQueryPredicateStep { type: type_, value_id },
    TSQuery => TSQuery {
        captures,
        predicate_values,
        capture_quantifiers,
        steps,
        pattern_map,
        predicate_steps,
        patterns,
        step_offsets,
        negated_fields,
        string_buffer,
        repeat_symbols_with_rootless_patterns,
        language,
        wildcard_root_pattern_count,
    },
};

/// Bit-fields of `QueryStep`.
/// The mask of each one is the associated const of `TSQueryStep` with the upper cased name.
const STEP_FLAGS: &[&str] = &[
    "is_named",
    "is_immediate",
    "is_last_child",
    "is_pass_through",
    "is_dead_end",
    "is_inside_alternation",
    "contains_captures",
    "root_pattern_guaranteed",
    "parent_pattern_guaranteed",
    "is_missing",
    "alternative_is_skip",
];

/// Variants of the C enum `TreeCursorStep` (tree_cursor.h), the C ones are prefixed with the enum name.
/// They must match the variants of `crate::TreeCursorStep`.
const CURSOR_STEPS: &[&str] = &["None", "Hidden", "Visible"];

// ---------------------------------------------------------------------------------------------
// Templates
// ---------------------------------------------------------------------------------------------

/// Placeholders are `@NAME@`, replaced by [`render`].
const PROBE_C_TEMPLATE: &str = r#"// @generated by build.rs
#include <stddef.h>
#include <stdint.h>
#include "@QUERY_C@"

typedef Array(uint8_t) ProbeArray;

// every measurement, in the order of the facts
uint64_t @LAYOUT_SYMBOL@[] = {
@MEASUREMENTS@};

// structs where only one flag is set, to find the position of each bit-field
@BIT_PROBES@"#;

const LAYOUT_RS_TEMPLATE: &str = r#"// @generated by build.rs, from the C sources in @SRC@
const _: () = {
    use std::mem::{align_of, offset_of, size_of};
@ASSERTS@};
"#;

const LAYOUT_SYMBOL: &str = "tsq_layout_probe";
const BIT_PROBE_PREFIX: &str = "tsq_probe_bit_";

fn render(template: &str, vars: &[(&str, &str)]) -> String {
    let mut out = template.to_string();
    for (name, value) in vars {
        out = out.replace(&format!("@{name}@"), value);
    }
    out
}

// ---------------------------------------------------------------------------------------------
// Facts
// ---------------------------------------------------------------------------------------------

/// Something measured in C that the rust side must agree with.
struct Fact {
    /// C expression (integer constant)
    c: String,
    /// rust expression that should evaluate to the same value
    rust: String,
    /// shown in the compilation error when they differ
    msg: String,
}

fn facts() -> Vec<Fact> {
    let mut facts = vec![];
    for Mirror { c, rust, fields } in MIRRORS {
        facts.push(Fact {
            c: format!("sizeof({c})"),
            rust: format!("size_of::<{rust}>()"),
            msg: format!("size of mirror `{rust}` differs from C `{c}`"),
        });
        facts.push(Fact {
            c: format!("_Alignof({c})"),
            rust: format!("align_of::<{rust}>()"),
            msg: format!("alignment of mirror `{rust}` differs from C `{c}`"),
        });
        for (c_field, rust_field) in *fields {
            facts.push(Fact {
                c: format!("offsetof({c}, {c_field})"),
                rust: format!("offset_of!({rust}, {rust_field})"),
                msg: format!("offset of `{rust}.{rust_field}` differs from C `{c}.{c_field}`"),
            });
        }
    }
    facts.push(Fact {
        c: "MAX_STEP_CAPTURE_COUNT".into(),
        rust: "MAX_STEP_CAPTURE_COUNT".into(),
        msg: "MAX_STEP_CAPTURE_COUNT differs from C".into(),
    });
    facts.push(Fact {
        c: "sizeof(TreeCursorStep)".into(),
        rust: "size_of::<crate::TreeCursorStep>()".into(),
        msg: "size of `TreeCursorStep` differs from C".into(),
    });
    for variant in CURSOR_STEPS {
        facts.push(Fact {
            c: format!("TreeCursorStep{variant}"),
            rust: format!("crate::TreeCursorStep::{variant} as u64"),
            msg: format!(
                "value of `TreeCursorStep::{variant}` differs from C `TreeCursorStep{variant}`"
            ),
        });
    }
    facts
}

// ---------------------------------------------------------------------------------------------

fn main() {
    println!("cargo:rerun-if-changed=build.rs");
    let out_dir = PathBuf::from(env::var_os("OUT_DIR").unwrap());
    let generated = out_dir.join("c_layout.rs");

    let Some((include, src)) = locate_tree_sitter_sources() else {
        println!(
            "cargo:warning=hyperast_tsquery: could not find tree-sitter's C sources, \
             the layout of the mirrored C structs is NOT checked"
        );
        fs::write(&generated, "// layout check skipped, no C sources found\n").unwrap();
        return;
    };
    for f in ["query.c", "tree_cursor.h", "array.h"] {
        println!("cargo:rerun-if-changed={}", src.join(f).display());
    }

    let facts = facts();

    // the C probe
    let measurements: String = facts
        .iter()
        .map(|f| format!("  (uint64_t) ({}),\n", f.c))
        .collect();
    let bit_probes: String = STEP_FLAGS
        .iter()
        .map(|flag| format!("QueryStep {BIT_PROBE_PREFIX}{flag} = {{ .{flag} = 1 }};\n"))
        .collect();
    let probe_c = out_dir.join("c_layout_probe.c");
    let query_c = src.join("query.c").display().to_string().replace('\\', "/");
    fs::write(
        &probe_c,
        render(
            PROBE_C_TEMPLATE,
            &[
                ("QUERY_C", &query_c),
                ("LAYOUT_SYMBOL", LAYOUT_SYMBOL),
                ("MEASUREMENTS", &measurements),
                ("BIT_PROBES", &bit_probes),
            ],
        ),
    )
    .unwrap();

    // compile it, *do not link it*: it would clash with the symbols of tree-sitter itself
    let objects = cc::Build::new()
        .cargo_metadata(false)
        .flag_if_supported("-std=c11")
        .include(&src)
        .include(&include)
        .define("_POSIX_C_SOURCE", "200112L")
        .define("_DEFAULT_SOURCE", None)
        .define("_DARWIN_C_SOURCE", None)
        .warnings(false)
        .file(&probe_c)
        .try_compile_intermediates()
        .unwrap_or_else(|e| {
            panic!(
                "\n\nCould not compile the C layout probe against tree-sitter's sources in {}:\n{e}\n\n\
                 A struct or field mirrored in `src/ffi_extra.rs` or `src/utils.rs` was probably \
                 renamed or removed by the tree-sitter version in use.\n\
                 Update the mirrors and the lists in `build.rs`.\n",
                src.display()
            )
        });
    let [object_path] = objects.as_slice() else {
        panic!("expected exactly one object file, got {objects:?}");
    };

    // read the measurements
    let data = fs::read(object_path).unwrap();
    let obj = object::File::parse(&*data).unwrap();
    let little = obj.endianness() == object::Endianness::Little;
    let read_u64 = |b: &[u8]| {
        let b: [u8; 8] = b.try_into().unwrap();
        if little {
            u64::from_le_bytes(b)
        } else {
            u64::from_be_bytes(b)
        }
    };
    let values: Vec<u64> = symbol_bytes(&obj, LAYOUT_SYMBOL, facts.len() * 8)
        .chunks_exact(8)
        .map(read_u64)
        .collect();
    let step_size = facts
        .iter()
        .zip(&values)
        .find_map(|(f, v)| (f.c == "sizeof(QueryStep)").then_some(*v))
        .unwrap() as usize;

    // generate the assertions
    let mut asserts = String::new();
    for (f, value) in facts.iter().zip(&values) {
        let Fact { rust, msg, .. } = f;
        writeln!(asserts, "    assert!({rust} == {value}, \"{msg}\");").unwrap();
    }
    // Bit-fields: find which bit is set in the struct where only this flag is set.
    // Bits are numbered from the first byte of the struct, LSB first in each byte.
    // The rust accessors read `bit_field: u16`, that is only equivalent on little endian.
    for flag in STEP_FLAGS {
        let mask = flag.to_uppercase();
        let bytes = symbol_bytes(&obj, &format!("{BIT_PROBE_PREFIX}{flag}"), step_size);
        let ones: u32 = bytes.iter().map(|b| b.count_ones()).sum();
        assert_eq!(
            ones, 1,
            "expected exactly one bit set for QueryStep.{flag}, got {bytes:?}"
        );
        let bit = bytes
            .iter()
            .enumerate()
            .find(|(_, b)| **b != 0)
            .map(|(i, b)| i * 8 + b.trailing_zeros() as usize)
            .unwrap();
        writeln!(asserts, "    assert!(TSQueryStep::{mask}.count_ones() == 1 && offset_of!(TSQueryStep, bit_field) * 8 + TSQueryStep::{mask}.trailing_zeros() as usize == {bit}, \"bit of `TSQueryStep::{mask}` differs from C `QueryStep.{flag}`\");").unwrap();
    }
    let src = src.display().to_string();
    fs::write(
        &generated,
        render(LAYOUT_RS_TEMPLATE, &[("SRC", &src), ("ASSERTS", &asserts)]),
    )
    .unwrap();
}

/// tree-sitter's build script exports the path of its `include` dir (it has a `links` key),
/// the sources are next to it.
fn locate_tree_sitter_sources() -> Option<(PathBuf, PathBuf)> {
    let include = PathBuf::from(env::var_os("DEP_TREE_SITTER_INCLUDE")?);
    let src = include.parent()?.join("src");
    for f in ["query.c", "tree_cursor.h"] {
        if !src.join(f).is_file() {
            return None;
        }
    }
    Some((include, src))
}

/// Bytes of a global defined in an object file.
fn symbol_bytes<'a>(obj: &object::File<'a>, name: &str, len: usize) -> &'a [u8] {
    // Mach-O (and 32 bit COFF) prefix C symbols with an underscore
    let prefixed = format!("_{name}");
    let sym = obj
        .symbols()
        .find(|s| s.name().is_ok_and(|n| n == name || n == prefixed))
        .unwrap_or_else(|| panic!("symbol {name} not found in the compiled C probe"));
    let section = obj
        .section_by_index(sym.section_index().expect("symbol without a section"))
        .unwrap();
    let data = section.data().unwrap();
    let start = (sym.address() - section.address()) as usize;

    &data[start..start + len]
}
