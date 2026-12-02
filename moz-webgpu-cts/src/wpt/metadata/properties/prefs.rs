//! Holds the [`PreferencesList`] property type.

use serde::Serialize;
use whippit::{
    metadata::ParseError,
    reexport::chumsky::{
        primitive::{any, choice, end, group, just, one_of},
        text::{ascii, inline_whitespace, newline},
        IterParser, Parser,
    },
};

#[derive(Clone, Debug, Default, Serialize)]
pub struct PreferencesList(pub Vec<(String, String)>);

impl PreferencesList {
    pub const IDENT: &str = "prefs";

    pub fn property_value_parser<'a>(
    ) -> impl Parser<'a, &'a str, PreferencesList, ParseError<'a>> + Clone {
        group((
            ascii::ident()
                .or(one_of("_-").to_slice())
                .repeated()
                .at_least(1)
                .separated_by(just('.'))
                .to_slice()
                .map(|s: &str| s.to_owned()),
            just(':').to(()),
            any()
                .and_is(choice((newline().to(()), end().to(()), one_of(",[]").to(()))).not())
                .repeated()
                .at_least(1)
                .to_slice()
                .map(|s: &str| s.to_owned())
                .labelled("pref. value"),
        ))
        .map(|(key, (), val)| (key, val))
        .separated_by(just(',').padded_by(inline_whitespace()))
        .collect()
        .map(PreferencesList)
        .delimited_by(
            just('[').padded_by(inline_whitespace()),
            just(']').padded_by(inline_whitespace()),
        )
    }
}
