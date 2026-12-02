//! Holds the [`ImplementationStatus`] property type.

use std::fmt::{self, Display, Formatter};

use clap::ValueEnum;
use enumset::EnumSetType;
use serde::Serialize;
use whippit::{
    metadata::ParseError,
    reexport::chumsky::{
        primitive::{choice, just},
        Parser,
    },
};

/// A `implementation-status` property value; see also the `implementation-status` entry in [WPT
/// upstream documentation].
///
/// [WPT upstream]: https://web-platform-tests.org/tools/wptrunner/docs/expectation.html#web-platform-tests-metadata
#[derive(Debug, Default, EnumSetType, Serialize, ValueEnum)]
pub enum ImplementationStatus {
    /// Indicates that functionality governing test(s) is implemented or currently being
    /// implemented, and generally expected to conform to tests.
    #[default]
    Implementing,
    /// Indicates that functionality governing test(s) is not yet implemented, but is intended to
    /// be eventually.
    Backlog,
    /// Indicates that functionality governing test(s) is not implemented, with no plans for
    /// eventual implementation.
    NotImplementing,
}

impl Display for ImplementationStatus {
    fn fmt(&self, f: &mut Formatter<'_>) -> fmt::Result {
        write!(
            f,
            "{}",
            match self {
                Self::Implementing => Self::IMPLEMENTING,
                Self::Backlog => Self::BACKLOG,
                Self::NotImplementing => Self::NOT_IMPLEMENTING,
            }
        )
    }
}

impl ImplementationStatus {
    pub(crate) const IDENT: &'static str = "implementation-status";
    const IMPLEMENTING: &'static str = "implementing";
    const BACKLOG: &'static str = "backlog";
    const NOT_IMPLEMENTING: &'static str = "not-implementing";

    pub(crate) fn property_ident_parser<'a>() -> impl Parser<'a, &'a str, (), ParseError<'a>> {
        just(Self::IDENT).to(())
    }

    pub(crate) fn property_value_parser<'a>(
    ) -> impl Clone + Parser<'a, &'a str, ImplementationStatus, ParseError<'a>> {
        choice((
            just(Self::BACKLOG).to(ImplementationStatus::Backlog),
            just(Self::IMPLEMENTING).to(ImplementationStatus::Implementing),
            just(Self::NOT_IMPLEMENTING).to(ImplementationStatus::NotImplementing),
        ))
    }
}
