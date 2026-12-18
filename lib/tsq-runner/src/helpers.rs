use tree_sitter::QueryError;
use tree_sitter::QueryErrorKind;
use tree_sitter::QueryProperty;

use crate::Language;
use crate::ffi;
use crate::predicate_error;

/// Initializes a [`ffi::TSQuery`] from the given source and language.
pub fn init_tsquery(source: &str, language: Language) -> Result<*mut ffi::TSQuery, QueryError> {
    let mut error_offset = 0u32;
    let mut error_type: ffi::TSQueryError = 0;
    let bytes = source.as_bytes();
    // Compile the query.
    let ptr = unsafe {
        ffi::ts_query_new(
            language.into_raw(),
            bytes.as_ptr().cast::<std::ffi::c_char>(),
            bytes.len() as u32,
            std::ptr::addr_of_mut!(error_offset),
            std::ptr::addr_of_mut!(error_type),
        )
    };

    // On failure, build an error based on the error code and offset.
    if ptr.is_null() {
        if error_type == ffi::TSQueryErrorLanguage {
            panic!();
        }

        let offset = error_offset as usize;
        let mut line_start = 0;
        let mut row = 0;
        let mut line_containing_error = None;
        for line in source.lines() {
            let line_end = line_start + line.len() + 1;
            if line_end > offset {
                line_containing_error = Some(line);
                break;
            }
            line_start = line_end;
            row += 1;
        }
        let column = offset - line_start;

        let kind;
        let message;
        match error_type {
            // Error types that report names
            ffi::TSQueryErrorNodeType | ffi::TSQueryErrorField | ffi::TSQueryErrorCapture => {
                let suffix = source.split_at(offset).1;
                let end_offset = suffix
                    .find(|c| !char::is_alphanumeric(c) && c != '_' && c != '-')
                    .unwrap_or(suffix.len());
                message = suffix.split_at(end_offset).0.to_string();
                kind = match error_type {
                    ffi::TSQueryErrorNodeType => QueryErrorKind::NodeType,
                    ffi::TSQueryErrorField => QueryErrorKind::Field,
                    ffi::TSQueryErrorCapture => QueryErrorKind::Capture,
                    _ => unreachable!(),
                };
            }

            // Error types that report positions
            _ => {
                message = line_containing_error.map_or_else(
                    || "Unexpected EOF".to_string(),
                    |line| line.to_string() + "\n" + " ".repeat(offset - line_start).as_str() + "^",
                );
                kind = match error_type {
                    ffi::TSQueryErrorStructure => QueryErrorKind::Structure,
                    _ => QueryErrorKind::Syntax,
                };
            }
        };

        return Err(QueryError {
            row,
            column,
            offset,
            message,
            kind,
        });
    };
    Ok(ptr)
}

pub(crate) fn parse_property(
    row: usize,
    function_name: &str,
    capture_names: &[&str],
    string_values: &[&str],
    args: &[ffi::TSQueryPredicateStep],
) -> Result<QueryProperty, QueryError> {
    if args.is_empty() || args.len() > 3 {
        return Err(predicate_error(
            row,
            format!(
                "Wrong number of arguments to {function_name} predicate. Expected 1 to 3, got {}.",
                args.len(),
            ),
        ));
    }

    let mut capture_id = None;
    let mut key = None;
    let mut value = None;

    for arg in args {
        if arg.type_ == ffi::TSQueryPredicateStepTypeCapture {
            if capture_id.is_some() {
                return Err(predicate_error(
                    row,
                    format!(
                        "Invalid arguments to {function_name} predicate. Unexpected second capture name @{}",
                        capture_names[arg.value_id as usize]
                    ),
                ));
            }
            capture_id = Some(arg.value_id as usize);
        } else if key.is_none() {
            key = Some(&string_values[arg.value_id as usize]);
        } else if value.is_none() {
            value = Some(string_values[arg.value_id as usize]);
        } else {
            return Err(predicate_error(
                row,
                format!(
                    "Invalid arguments to {function_name} predicate. Unexpected third argument @{}",
                    string_values[arg.value_id as usize]
                ),
            ));
        }
    }

    if let Some(key) = key {
        Ok(QueryProperty::new(key, value, capture_id))
    } else {
        Err(predicate_error(
            row,
            format!("Invalid arguments to {function_name} predicate. Missing key argument",),
        ))
    }
}
