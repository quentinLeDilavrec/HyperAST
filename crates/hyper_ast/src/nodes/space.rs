use std::fmt::{Debug, Display, Write};


#[derive(Hash, PartialEq, Eq, Copy, Clone)]
pub enum Space {
    Space,
    NewLine,
    CariageReturn,
    Tabulation,
    ParentIndentation,
}

/// Short code of each variant, e.g., `Space::NewLine` is `n`.
impl Display for Space {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Space::Space => write!(f, "s"),
            Space::NewLine => write!(f, "n"),
            Space::CariageReturn => write!(f, "r"),
            Space::Tabulation => write!(f, "t"),
            Space::ParentIndentation => write!(f, "0"),
        }
    }
}

impl Debug for Space {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        Display::fmt(self, f)
    }
}

impl Space {
    /// Writes the actual whitespace, `p` being the indentation of the parent.
    pub fn fmt<W: Write>(&self, w: &mut W, p: &str) -> std::fmt::Result {
        match self {
            Space::Space => write!(w, " "),
            Space::NewLine => writeln!(w),
            Space::CariageReturn => write!(w, "\r"),
            Space::Tabulation => write!(w, "\t"),
            Space::ParentIndentation => write!(w, "{}", p),
        }
    }

    /// The actual whitespace, except for [`Space::ParentIndentation`] that needs a parent.
    pub fn to_string(&self) -> &str {
        match self {
            Space::Space => " ",
            Space::NewLine => "\n",
            Space::CariageReturn => "\r",
            Space::Tabulation => "\t",
            Space::ParentIndentation => "0",
        }
    }
}

const NL: char = '\n';
const CR: char = '\r';

impl Space {
    fn from_byte(x: u8) -> Option<Space> {
        match x as char {
            ' ' | '\u{000C}' => Some(Space::Space),
            NL => Some(Space::NewLine),
            '\t' => Some(Space::Tabulation),
            CR => Some(Space::CariageReturn),
            _ => None,
        }
    }

    /// Lenient, anything that is not a known whitespace is considered as [`Space::Space`].
    pub fn format_indentation(spaces: &[u8]) -> Vec<Space> {
        spaces
            .iter()
            .map(|x| {
                Self::from_byte(*x).unwrap_or_else(|| {
                    log::debug!("{:?}", *x as char);
                    log::trace!("{:?}", std::str::from_utf8(spaces));
                    Space::Space
                })
            })
            .collect()
    }

    /// Strict, `None` if there is anything else than known whitespaces.
    pub fn try_format_indentation(spaces: &[u8]) -> Option<Vec<Space>> {
        spaces
            .iter()
            .map(|x| {
                let r = Self::from_byte(*x);
                if r.is_none() {
                    log::debug!("{:?}", *x as char);
                }
                r
            })
            .collect()
    }

    /// Replaces, from left to right, each non-overlapping occurrence of `indentation`
    /// in `spaces` by a single [`Space::ParentIndentation`].
    pub fn replace_indentation(indentation: &[Space], spaces: &[Space]) -> Vec<Space> {
        let mut r = Vec::with_capacity(spaces.len());
        let mut i = 0;
        while i < spaces.len() {
            if !indentation.is_empty() && spaces[i..].starts_with(indentation) {
                r.push(Space::ParentIndentation);
                i += indentation.len();
            } else {
                r.push(spaces[i]);
                i += 1;
            }
        }
        r
    }
}

