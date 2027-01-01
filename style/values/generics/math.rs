/* This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at https://mozilla.org/MPL/2.0/. */

//! Generic types for the internal MathML presentation-attribute properties.

use crate::derives::*;

/// A MathML length attribute value.
/// A leading `+` or `-` is relative to the pseudo-unit it adjusts.
#[allow(missing_docs)]
#[derive(
    Clone,
    Debug,
    MallocSizeOf,
    PartialEq,
    SpecifiedValueInfo,
    ToComputedValue,
    ToCss,
    ToResolvedValue,
    ToShmem,
    ToTyped,
)]
#[typed(todo_derive_fields)]
#[repr(C, u8)]
pub enum GenericMathLength<LengthPercent> {
    /// The attribute is absent.
    None,
    Absolute(LengthPercent),
    Relative(LengthPercent),
}

pub use self::GenericMathLength as MathLength;

/// A MathML `linethickness` attribute value, which is also `medium` when the
/// attribute is absent.
#[allow(missing_docs)]
#[derive(
    Clone,
    Debug,
    MallocSizeOf,
    PartialEq,
    SpecifiedValueInfo,
    ToComputedValue,
    ToCss,
    ToResolvedValue,
    ToShmem,
    ToTyped,
)]
#[typed(todo_derive_fields)]
#[repr(C, u8)]
pub enum GenericMathLineThickness<LengthPercent> {
    Thin,
    Medium,
    Thick,
    Length(LengthPercent),
}

pub use self::GenericMathLineThickness as MathLineThickness;
