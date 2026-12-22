/* This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at https://mozilla.org/MPL/2.0/. */

//! Specified values for the internal MathML presentation-attribute properties.
//! <https://w3c.github.io/mathml-core/#dictionary-based-attributes>

use crate::derives::*;
use crate::parser::{Parse, ParserContext};
use crate::values::generics::math::{GenericMathLength, GenericMathLineThickness};
use crate::values::specified::LengthPercentage;
use cssparser::Parser;
use style_traits::ParseError;

/// A MathML length attribute value. A leading sign keeps it distinguishable
/// from an absolute value, since it is relative to the pseudo-unit it adjusts.
pub type MathLength = GenericMathLength<LengthPercentage>;

/// A MathML `linethickness` attribute value.
pub type MathLineThickness = GenericMathLineThickness<LengthPercentage>;

impl Parse for MathLength {
    fn parse(context: &ParserContext, input: &mut Parser) -> Result<Self, ParseError> {
        Ok(Self::Absolute(LengthPercentage::parse_non_negative(
            context, input,
        )?))
    }
}

impl Parse for MathLineThickness {
    fn parse(context: &ParserContext, input: &mut Parser) -> Result<Self, ParseError> {
        if let Ok(keyword) = input.try_parse(|input| {
            Ok(try_match_ident_ignore_ascii_case! { input,
                "thin" => MathLineThickness::Thin,
                "medium" => MathLineThickness::Medium,
                "thick" => MathLineThickness::Thick,
            })
        }) {
            return Ok(keyword);
        }
        Ok(Self::Length(LengthPercentage::parse(context, input)?))
    }
}

/// The `form` of an embellished operator, or `None` if the form is not
/// specified and must be inferred from the operator's position.
#[allow(missing_docs)]
#[derive(
    Clone,
    Copy,
    Debug,
    Deserialize,
    Eq,
    FromPrimitive,
    Hash,
    MallocSizeOf,
    Parse,
    PartialEq,
    Serialize,
    SpecifiedValueInfo,
    ToComputedValue,
    ToCss,
    ToResolvedValue,
    ToShmem,
    ToTyped,
)]
#[repr(u8)]
pub enum MathForm {
    None,
    Prefix,
    Infix,
    Postfix,
}

/// A boolean MathML attribute, with `None` for an absent attribute.
#[allow(missing_docs)]
#[derive(
    Clone,
    Copy,
    Debug,
    Deserialize,
    Eq,
    FromPrimitive,
    Hash,
    MallocSizeOf,
    Parse,
    PartialEq,
    Serialize,
    SpecifiedValueInfo,
    ToComputedValue,
    ToCss,
    ToResolvedValue,
    ToShmem,
    ToTyped,
)]
#[repr(u8)]
pub enum MathBoolean {
    None,
    False,
    True,
}

