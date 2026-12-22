/* This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at https://mozilla.org/MPL/2.0/. */

//! Specified values and presentational-hint declarations for internal MathML attributes.
//! <https://w3c.github.io/mathml-core/#dictionary-based-attributes>
//!
//! These `math-*` longhands are not exposed to CSS (`enabled_in = ""`), so the
//! MathML attribute-to-declaration mapping lives next to the values it creates.
//! The mapping enforces element-specific attribute acceptance and syntax that a
//! CSS value parser cannot express, such as `mpadded` pseudo-units with a
//! leading sign and the tri-state `MathBoolean`. Servo's `MathMLElement`
//! presentational hints are the only caller.

use crate::LocalName;
use crate::derives::*;
use crate::parser::{Parse, ParserContext};
use crate::properties::PropertyDeclaration;
use crate::values::generics::math::{GenericMathLength, GenericMathLineThickness};
use crate::values::specified::text::TextTransform;
use crate::values::specified::{
    Integer, LengthPercentage, LengthPercentageOrAuto, MathDepth, MathStyle,
};
use cssparser::Parser;
use style_traits::{ParseError, StyleParseErrorKind};

/// A MathML length attribute value. A leading sign keeps it distinguishable
/// from an absolute value, since it is relative to the pseudo-unit it adjusts.
pub type MathLength = GenericMathLength<LengthPercentage>;

/// A MathML `linethickness` attribute value.
pub type MathLineThickness = GenericMathLineThickness<LengthPercentage>;

impl Parse for MathLength {
    /// The property is internal, so this impl only satisfies codegen. Attributes
    /// are parsed by `math_length`, which also accepts relative values.
    fn parse(context: &ParserContext, input: &mut Parser) -> Result<Self, ParseError> {
        Ok(Self::Absolute(LengthPercentage::parse_non_negative(
            context, input,
        )?))
    }
}

impl Parse for MathLineThickness {
    /// The property is internal, so this impl only satisfies codegen. It still
    /// matches the attribute parser by rejecting `calc()`, which `linethickness`
    /// does not allow.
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
        let length = LengthPercentage::parse(context, input)?;
        if matches!(length, LengthPercentage::Calc(..)) {
            return Err(ParseError::custom(StyleParseErrorKind::UnspecifiedError));
        }
        Ok(Self::Length(length))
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

/// Maps a MathML presentational attribute to its internal `math-*` declaration.
/// Servo calls this from `MathMLElement` presentational hints for attributes on
/// MathML elements.
pub fn attribute_declaration(
    element: &LocalName,
    attribute: &LocalName,
    value: &str,
    context: &ParserContext,
) -> Option<PropertyDeclaration> {
    let value = value.trim_ascii();

    // `displaystyle` and `scriptlevel` apply to every MathML element.
    if *attribute == local_name!("displaystyle") {
        let style = if value.eq_ignore_ascii_case("true") {
            MathStyle::Normal
        } else if value.eq_ignore_ascii_case("false") {
            MathStyle::Compact
        } else {
            return None;
        };
        return Some(PropertyDeclaration::MathStyle(style));
    }
    if *attribute == local_name!("scriptlevel") {
        return Some(PropertyDeclaration::MathDepth(script_level(
            value, context,
        )?));
    }

    if *element == local_name!("mi")
        && *attribute == local_name!("mathvariant")
        && value.eq_ignore_ascii_case("normal")
    {
        return Some(PropertyDeclaration::TextTransform(TextTransform::none()));
    }

    if *element == local_name!("mo") {
        if *attribute == local_name!("form") {
            return Some(PropertyDeclaration::MathForm(operator_form(value)?));
        }
        let is_lspace = *attribute == local_name!("lspace");
        if is_lspace || *attribute == local_name!("rspace") {
            let mut parser = Parser::new(value);
            let length = LengthPercentage::parse(context, &mut parser).ok()?;
            parser.expect_exhausted().ok()?;
            let length = LengthPercentageOrAuto::LengthPercentage(length);
            return Some(if is_lspace {
                PropertyDeclaration::MathLspace(length)
            } else {
                PropertyDeclaration::MathRspace(length)
            });
        }
        let declaration = match attribute.as_ref() {
            "stretchy" => Some(PropertyDeclaration::MathStretchy(boolean(value)?)),
            "symmetric" => Some(PropertyDeclaration::MathSymmetric(boolean(value)?)),
            "largeop" => Some(PropertyDeclaration::MathLargeop(boolean(value)?)),
            "movablelimits" => Some(PropertyDeclaration::MathMovablelimits(boolean(value)?)),
            "accent" => Some(PropertyDeclaration::MathAccent(boolean(value)?)),
            "minsize" => Some(PropertyDeclaration::MathMinsize(stretch_size(
                value, context,
            )?)),
            "maxsize" => Some(PropertyDeclaration::MathMaxsize(stretch_size(
                value, context,
            )?)),
            _ => None,
        };
        return declaration;
    }

    if *element == local_name!("mpadded") {
        let declaration = match attribute.as_ref() {
            "width" => PropertyDeclaration::MathMpaddedWidth,
            "height" => PropertyDeclaration::MathMpaddedHeight,
            "depth" => PropertyDeclaration::MathMpaddedDepth,
            "voffset" => PropertyDeclaration::MathMpaddedVoffset,
            "lspace" => PropertyDeclaration::MathMpaddedLspace,
            "rspace" => PropertyDeclaration::MathMpaddedRspace,
            _ => return None,
        };
        return Some(declaration(math_length(value, context)?));
    }

    if *element == local_name!("mspace") {
        let declaration = match attribute.as_ref() {
            "width" => PropertyDeclaration::MathMspaceWidth,
            "height" => PropertyDeclaration::MathMspaceHeight,
            "depth" => PropertyDeclaration::MathMspaceDepth,
            _ => return None,
        };
        let length = LengthPercentageOrAuto::LengthPercentage(length_percentage(value, context)?);
        return Some(declaration(length));
    }

    if *element == local_name!("mfrac") {
        if *attribute != local_name!("linethickness") {
            return None;
        }
        return Some(PropertyDeclaration::MathLinethickness(line_thickness(
            value, context,
        )?));
    }

    let (accepts_accent, accepts_accent_under) = if *element == local_name!("mover") {
        (true, false)
    } else if *element == local_name!("munder") {
        (false, true)
    } else if *element == local_name!("munderover") {
        (true, true)
    } else {
        return None;
    };
    let value = boolean(value)?;
    if *attribute == local_name!("accent") && accepts_accent {
        Some(PropertyDeclaration::MathAccent(value))
    } else if *attribute == local_name!("accentunder") && accepts_accent_under {
        Some(PropertyDeclaration::MathAccentUnder(value))
    } else {
        None
    }
}

/// Parses `scriptlevel`, where a leading sign makes the depth relative.
/// <https://w3c.github.io/mathml-core/#the-displaystyle-and-scriptlevel-attributes>
fn script_level(value: &str, context: &ParserContext) -> Option<MathDepth> {
    let digits = value.strip_prefix(['+', '-']).unwrap_or(value);
    if digits.is_empty() || !digits.bytes().all(|byte| byte.is_ascii_digit()) {
        return None;
    }
    let mut parser = Parser::new(value);
    let level = Integer::parse(context, &mut parser).ok()?;
    if value.starts_with(['+', '-']) {
        Some(MathDepth::Add(level))
    } else {
        Some(MathDepth::Absolute(level))
    }
}

/// Parses a non-negative `<length-percentage>` attribute value.
fn length_percentage(value: &str, context: &ParserContext) -> Option<LengthPercentage> {
    let mut parser = Parser::new(value);
    let length = LengthPercentage::parse_non_negative(context, &mut parser).ok()?;
    parser.expect_exhausted().ok()?;
    Some(length)
}

/// Parses a MathML length attribute value. A leading `+` or `-` makes the
/// value relative to its pseudo-unit, and relative values may be negative.
fn math_length(value: &str, context: &ParserContext) -> Option<MathLength> {
    if value.starts_with('+') || value.starts_with('-') {
        let mut parser = Parser::new(value);
        let length = LengthPercentage::parse(context, &mut parser).ok()?;
        parser.expect_exhausted().ok()?;
        return Some(MathLength::Relative(length));
    }
    Some(MathLength::Absolute(length_percentage(value, context)?))
}

/// Parses `linethickness` as a keyword or plain length, rejecting `calc()`.
/// <https://w3c.github.io/mathml-core/#fractions-mfrac>
fn line_thickness(value: &str, context: &ParserContext) -> Option<MathLineThickness> {
    if value.eq_ignore_ascii_case("thin") {
        return Some(MathLineThickness::Thin);
    }
    if value.eq_ignore_ascii_case("medium") {
        return Some(MathLineThickness::Medium);
    }
    if value.eq_ignore_ascii_case("thick") {
        return Some(MathLineThickness::Thick);
    }
    let mut parser = Parser::new(value);
    let length = LengthPercentage::parse(context, &mut parser).ok()?;
    parser.expect_exhausted().ok()?;
    if matches!(length, LengthPercentage::Calc(..)) {
        return None;
    }
    Some(MathLineThickness::Length(length))
}

/// Parses `minsize` and `maxsize`, keeping negative values for later clamping.
/// <https://w3c.github.io/mathml-core/#layout-of-operators>
fn stretch_size(value: &str, context: &ParserContext) -> Option<LengthPercentageOrAuto> {
    let mut parser = Parser::new(value);
    let length = LengthPercentage::parse(context, &mut parser).ok()?;
    parser.expect_exhausted().ok()?;
    Some(LengthPercentageOrAuto::LengthPercentage(length))
}

/// Parses the `form` attribute value, which is ASCII case-insensitive.
fn operator_form(value: &str) -> Option<MathForm> {
    Some(if value.eq_ignore_ascii_case("prefix") {
        MathForm::Prefix
    } else if value.eq_ignore_ascii_case("infix") {
        MathForm::Infix
    } else if value.eq_ignore_ascii_case("postfix") {
        MathForm::Postfix
    } else {
        return None;
    })
}

/// Parses a boolean attribute value, which is ASCII case-insensitive.
fn boolean(value: &str) -> Option<MathBoolean> {
    if value.eq_ignore_ascii_case("true") {
        Some(MathBoolean::True)
    } else if value.eq_ignore_ascii_case("false") {
        Some(MathBoolean::False)
    } else {
        None
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::context::QuirksMode;
    use crate::stylesheets::{CssRuleType, Namespaces, Origin, UrlExtraData};
    use crate::substitution::AttrTaint;
    use std::borrow::Cow;
    use style_traits::{ParsingMode, ToCss};

    fn with_context<T>(f: impl FnOnce(&ParserContext) -> T) -> T {
        let url_data: UrlExtraData = url::Url::parse("about:blank").unwrap().into();
        let context = ParserContext::new(
            Origin::Author,
            &url_data,
            Some(CssRuleType::Style),
            ParsingMode::DEFAULT,
            QuirksMode::NoQuirks,
            Cow::Owned(Namespaces::default()),
            None,
            None,
            AttrTaint::default(),
        );
        f(&context)
    }

    #[test]
    fn attribute_declarations() {
        with_context(|context| {
            let mo = local_name!("mo");
            let mover = local_name!("mover");
            let munder = local_name!("munder");
            let munderover = local_name!("munderover");
            let form = local_name!("form");
            let lspace = local_name!("lspace");
            let accent = local_name!("accent");
            let accentunder = local_name!("accentunder");
            let mpadded = LocalName::from("mpadded");
            let mspace = LocalName::from("mspace");
            let mfrac = LocalName::from("mfrac");
            let width = LocalName::from("width");
            let voffset = LocalName::from("voffset");
            let linethickness = LocalName::from("linethickness");
            let mstyle = local_name!("mstyle");
            let stretchy = local_name!("stretchy");
            let symmetric = local_name!("symmetric");
            let largeop = local_name!("largeop");
            let movablelimits = local_name!("movablelimits");
            let minsize = local_name!("minsize");
            let maxsize = local_name!("maxsize");
            let mi = local_name!("mi");
            let displaystyle = local_name!("displaystyle");
            let scriptlevel = local_name!("scriptlevel");

            assert!(matches!(
                attribute_declaration(&mo, &form, "PREFIX", context),
                Some(PropertyDeclaration::MathForm(MathForm::Prefix))
            ));
            assert!(attribute_declaration(&mo, &form, "middle", context).is_none());
            assert!(matches!(
                attribute_declaration(&mo, &lspace, "1em", context),
                Some(PropertyDeclaration::MathLspace(
                    LengthPercentageOrAuto::LengthPercentage(_)
                ))
            ));
            assert!(attribute_declaration(&mo, &lspace, "1em 2em", context).is_none());
            assert!(matches!(
                attribute_declaration(&mover, &accent, "TRUE", context),
                Some(PropertyDeclaration::MathAccent(MathBoolean::True))
            ));
            assert!(attribute_declaration(&mover, &accentunder, "true", context).is_none());
            assert!(attribute_declaration(&munder, &accent, "true", context).is_none());
            assert!(matches!(
                attribute_declaration(&munderover, &accentunder, "true", context),
                Some(PropertyDeclaration::MathAccentUnder(MathBoolean::True))
            ));
            assert!(matches!(
                attribute_declaration(&mpadded, &width, "2em", context),
                Some(PropertyDeclaration::MathMpaddedWidth(MathLength::Absolute(
                    _
                )))
            ));
            assert!(matches!(
                attribute_declaration(&mpadded, &width, "+2em", context),
                Some(PropertyDeclaration::MathMpaddedWidth(MathLength::Relative(
                    _
                )))
            ));
            assert!(matches!(
                attribute_declaration(&mpadded, &width, "-1em", context),
                Some(PropertyDeclaration::MathMpaddedWidth(MathLength::Relative(
                    _
                )))
            ));
            assert!(attribute_declaration(&mpadded, &width, "-1px", context).is_some());
            assert!(attribute_declaration(&mpadded, &width, "2em 3em", context).is_none());
            assert!(matches!(
                attribute_declaration(&mpadded, &voffset, "10%", context),
                Some(PropertyDeclaration::MathMpaddedVoffset(
                    MathLength::Absolute(_)
                ))
            ));
            assert!(attribute_declaration(&mpadded, &accent, "true", context).is_none());
            assert!(matches!(
                attribute_declaration(&mspace, &width, "1em", context),
                Some(PropertyDeclaration::MathMspaceWidth(
                    LengthPercentageOrAuto::LengthPercentage(_)
                ))
            ));
            assert!(attribute_declaration(&mspace, &lspace, "1em", context).is_none());
            assert!(matches!(
                attribute_declaration(&mfrac, &linethickness, "thick", context),
                Some(PropertyDeclaration::MathLinethickness(
                    MathLineThickness::Thick
                ))
            ));
            assert!(matches!(
                attribute_declaration(&mfrac, &linethickness, "0.5em", context),
                Some(PropertyDeclaration::MathLinethickness(
                    MathLineThickness::Length(_)
                ))
            ));
            assert!(attribute_declaration(&mfrac, &linethickness, "1em 2em", context).is_none());
            // A negative thickness is valid and means zero, so it must not fall back to `medium`.
            assert!(matches!(
                attribute_declaration(&mfrac, &linethickness, "-1.23em", context),
                Some(PropertyDeclaration::MathLinethickness(
                    MathLineThickness::Length(_)
                ))
            ));
            assert!(attribute_declaration(&mfrac, &linethickness, "5", context).is_none());
            assert!(attribute_declaration(&mfrac, &linethickness, "calc(20px)", context).is_none());
            assert!(attribute_declaration(&mo, &linethickness, "thick", context).is_none());
            assert!(matches!(
                attribute_declaration(&mo, &stretchy, "TRUE", context),
                Some(PropertyDeclaration::MathStretchy(MathBoolean::True))
            ));
            assert!(matches!(
                attribute_declaration(&mo, &symmetric, "false", context),
                Some(PropertyDeclaration::MathSymmetric(MathBoolean::False))
            ));
            assert!(matches!(
                attribute_declaration(&mo, &largeop, "true", context),
                Some(PropertyDeclaration::MathLargeop(MathBoolean::True))
            ));
            assert!(matches!(
                attribute_declaration(&mo, &movablelimits, "true", context),
                Some(PropertyDeclaration::MathMovablelimits(MathBoolean::True))
            ));
            // An invalid boolean is no declaration, so the dictionary keeps the property.
            assert!(attribute_declaration(&mo, &stretchy, "1", context).is_none());
            // The operator attributes are `mo` only.
            assert!(attribute_declaration(&mi, &largeop, "true", context).is_none());
            assert!(matches!(
                attribute_declaration(&mo, &minsize, "4em", context),
                Some(PropertyDeclaration::MathMinsize(
                    LengthPercentageOrAuto::LengthPercentage(_)
                ))
            ));
            // A negative size is valid and the layout clamps it to zero.
            assert!(matches!(
                attribute_declaration(&mo, &minsize, "-2em", context),
                Some(PropertyDeclaration::MathMinsize(
                    LengthPercentageOrAuto::LengthPercentage(_)
                ))
            ));
            assert!(matches!(
                attribute_declaration(&mo, &maxsize, "50%", context),
                Some(PropertyDeclaration::MathMaxsize(
                    LengthPercentageOrAuto::LengthPercentage(_)
                ))
            ));
            assert!(attribute_declaration(&mo, &maxsize, "auto", context).is_none());
            assert!(attribute_declaration(&mo, &minsize, "1em 2em", context).is_none());
            assert!(matches!(
                attribute_declaration(&mstyle, &displaystyle, "TRUE", context),
                Some(PropertyDeclaration::MathStyle(MathStyle::Normal))
            ));
            assert!(matches!(
                attribute_declaration(&mo, &displaystyle, "false", context),
                Some(PropertyDeclaration::MathStyle(MathStyle::Compact))
            ));
            assert!(attribute_declaration(&mstyle, &displaystyle, "1", context).is_none());
            let script_depth = |element: &LocalName, value: &str| match attribute_declaration(
                element,
                &scriptlevel,
                value,
                context,
            ) {
                Some(PropertyDeclaration::MathDepth(depth)) => Some(depth.to_css_string()),
                _ => None,
            };
            assert_eq!(script_depth(&mstyle, "3").as_deref(), Some("3"));
            assert_eq!(script_depth(&mi, "+2").as_deref(), Some("add(2)"));
            assert_eq!(script_depth(&mstyle, "-1").as_deref(), Some("add(-1)"));
            assert_eq!(script_depth(&mstyle, "1.5"), None);
            assert_eq!(script_depth(&mstyle, "auto-add"), None);
            assert_eq!(script_depth(&mstyle, "calc(2)"), None);
            assert_eq!(script_depth(&mstyle, ""), None);
        })
    }
}
