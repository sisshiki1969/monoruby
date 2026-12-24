use super::*;

#[derive(Debug, Clone, PartialEq)]
pub struct ParseErr {
    pub(crate) kind: ParseErrDiagnostics,
    pub loc: Loc,
    pub source_info: SourceInfoRef,
}

#[derive(Clone, PartialEq)]
pub(crate) struct ParseErrDiagnostics {
    /// What prism reported for a source that does not parse, as the
    /// error CRuby raises for it (`pm_parse_process_error`): its class,
    /// and its message in the encoding of the source (#2230).
    pub level: crate::parser::ErrorLevel,
    pub message: Vec<u8>,
    pub encoding: crate::value::Encoding,
}

impl std::fmt::Debug for ParseErrDiagnostics {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        let level = self.level;
        write!(f, "{level:?} ({})", String::from_utf8_lossy(&self.message))
    }
}
