use std::fmt::{Debug, Display};

use crate::{Query, Symbol, step::QueryStep};

impl Debug for Query {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("Query")
            // .field("steps", &self.steps)
            .field("pattern_map", &self.pattern_map)
            .field("pattern_map2", &self.pattern_map2)
            .field("patterns", &self.patterns)
            // .field("step_offsets", &self.step_offsets)
            // .field("negated_fields", &self.negated_fields)
            .field("language", &self.language)
            .field(
                "wildcard_root_pattern_count",
                &self.wildcard_root_pattern_count,
            )
            .field("capture_names", &self.capture_names)
            .field("capture_quantifiers_vec", &self.capture_quantifiers_vec)
            .field("text_predicates", &self.text_predicates)
            .field("property_predicates", &self.property_predicates)
            .field("property_settings", &self.property_settings)
            .field("general_predicates", &self.general_predicates)
            .field("immediate_predicates", &self.immediate_predicates)
            .field("precomputed_patterns", &self.precomputed_patterns)
            .field("used_precomputed", &self.used_precomputed)
            .field("enabled_pattern_map", &self.enabled_pattern_map)
            .field("enabled_pattern_count", &self.enabled_pattern_count)
            .finish()
    }
}

impl Display for Query {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        for (i, step) in self.steps.iter().enumerate() {
            write!(f, "  {:>2}: ", i)?;
            print_query_step(self, step, f)?;
            writeln!(f, ",")?;
        }
        Ok(())
    }
}

pub(crate) fn print_query_step(
    query: &Query,
    step: &QueryStep,
    f: &mut std::fmt::Formatter<'_>,
) -> std::fmt::Result {
    write!(f, "{{")?;
    if step.done() {
        write!(f, "   ")?;
    } else {
        write!(f, "{:>2} ", step.depth)?;
    }
    if step.done() {
        write!(f, "DONE")?;
    } else if step.is_dead_end() {
        write!(f, "dead_end")?;
    } else if step.is_pass_through() {
        write!(f, "pass_through")?;
    } else {
        write!(f, "symbol: ")?;
        if step.supertype_symbol != Symbol::WILDCARD_SYMBOL {
            if let Some(s) = step.supertype_symbol.symbol_name(query) {
                write!(f, "{}/", s)?
            } else {
                write!(f, "{}/", step.supertype_symbol.to_usize())?
            }
        }
        if step.symbol != Symbol::WILDCARD_SYMBOL {
            if let Some(s) = step.symbol.symbol_name(query) {
                write!(f, "{}", s)?
            } else {
                write!(f, "{}", step.symbol.to_usize())?
            }
        } else {
            write!(f, "*")?
        }
    }
    if step.is_named() {
        write!(f, ", named")?;
    }
    if step.is_immediate() {
        write!(f, ", immediate")?;
    }
    if step.is_last_child() {
        write!(f, ", last_child")?;
    }
    if step.is_inside_alternation() {
        write!(f, ", is_inside_alternation")?;
    }
    if step.contains_captures() {
        write!(f, ", contains_captures")?;
    }
    if step.root_pattern_guaranteed() {
        write!(f, ", root_pattern_guaranteed")?;
    }
    if step.parent_pattern_guaranteed() {
        write!(f, ", parent_pattern_guaranteed")?;
    }
    if step.is_missing() {
        write!(f, ", is_missing")?;
    }
    if step.alternative_is_skip() {
        write!(f, ", alternative_is_skip")?;
    }
    if let Some(imm) = step.immediate_pred() {
        write!(f, ", imm:{}", imm)?;
    }

    if step.field > 0 {
        if let Some(s) = field_name(query, step.field) {
            write!(f, ", field: {}", s)?
        } else {
            write!(f, ", field: {}", step.field)?
        }
    }
    if let Some(alt) = step.alternative_index() {
        write!(f, ", alternative: {}", alt)?;
    }
    write!(f, "}}")?;
    // NOTE C is not always zerowing the 7 unused bits so lets mask them
    write!(f, " bitfield: {:b}", step.bit_field)
}

pub(crate) fn symbol_name(query: &Query, symbol: tree_sitter::ffi::TSSymbol) -> Option<&str> {
    let ptr = unsafe { tree_sitter::ffi::ts_language_symbol_name(query.language, symbol) };
    if !ptr.is_null() {
        Some(unsafe { std::ffi::CStr::from_ptr(ptr) }.to_str().unwrap())
    } else {
        None
    }
}

pub(crate) fn field_name(query: &Query, field: tree_sitter::ffi::TSFieldId) -> Option<&str> {
    let ptr = unsafe { tree_sitter::ffi::ts_language_field_name_for_id(query.language, field) };
    if !ptr.is_null() {
        Some(unsafe { std::ffi::CStr::from_ptr(ptr) }.to_str().unwrap())
    } else {
        None
    }
}
