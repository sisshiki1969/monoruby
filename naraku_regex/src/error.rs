use crate::*;

/// An error of compiling or of matching, with its message in Onigmo's
/// wording (see [`crate::messages`]).
#[derive(Debug, Clone)]
pub struct OnigmoError {
    message: String,
    span: Option<(usize, usize)>,
    code: Option<isize>,
    naraku: Option<nk_error_t>,
}

impl std::fmt::Display for OnigmoError {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "{}", self.message)
    }
}

impl OnigmoError {
    pub(crate) fn new_with_span(message: impl Into<String>, span: Option<(usize, usize)>) -> Self {
        Self {
            message: message.into(),
            span,
            code: None,
            naraku: None,
        }
    }

    pub(crate) fn new(message: impl Into<String>) -> Self {
        Self::new_with_span(message, None)
    }

    pub(crate) fn with_codes(mut self, code: Option<isize>, naraku: nk_error_t) -> Self {
        self.code = code;
        self.naraku = Some(naraku);
        self
    }

    pub fn message(&self) -> &str {
        &self.message
    }

    /// The place in the pattern (start, end in bytes) a compile error is
    /// about, when naraku gave one.
    pub fn span(&self) -> Option<(usize, usize)> {
        self.span
    }

    /// The Onigmo error code this corresponds to, where there is one.
    pub fn code(&self) -> Option<isize> {
        self.code
    }

    /// naraku's own error code.
    pub fn naraku_code(&self) -> Option<nk_error_t> {
        self.naraku
    }

    /// naraku's own message for this error.
    pub fn naraku_message(&self) -> Option<&'static str> {
        self.naraku.map(messages::naraku_error_message)
    }

    /// Whether the match was cut short by the deadline set with
    /// [`crate::set_deadline`] (or a `(*timeout=...)` switch), rather than
    /// failing for a reason in the pattern or the subject: Ruby's
    /// `Regexp::TimeoutError`.
    pub fn is_timeout(&self) -> bool {
        self.code == Some(ONIGERR_TIMEOUT as isize)
    }

    /// An error of a matching.
    pub(crate) fn from_match_error(err: nk_error_t) -> Self {
        let (code, message) = match err {
            NK_ERR_MATCH_TIMEOUT | NK_ERR_MATCH_INTERRUPTED => {
                (ONIGERR_TIMEOUT, "regexp match timeout")
            }
            NK_ERR_MATCH_STACK_LIMIT_EXCEEDED => {
                (ONIGERR_MATCH_STACK_LIMIT_OVER, "match-stack limit over")
            }
            NK_ERR_MEMORY_ALLOCATION_FAILED => (ONIGERR_MEMORY, "failed to allocate memory"),
            NK_ERR_INVALID_BYTE_SEQUENCE => {
                (ONIGERR_INVALID_WIDE_CHAR_VALUE, "invalid byte sequence")
            }
            _ => {
                return Self::new(messages::naraku_error_message(err)).with_codes(None, err);
            }
        };
        Self::new(message).with_codes(Some(code as isize), err)
    }
}
