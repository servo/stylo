/* This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at https://mozilla.org/MPL/2.0/. */

//! Computed values for the internal MathML presentation-attribute properties.

use crate::values::computed::LengthPercentage;
use crate::values::generics::math::{GenericMathLength, GenericMathLineThickness};

/// A computed MathML length attribute value.
pub type MathLength = GenericMathLength<LengthPercentage>;

/// A computed MathML `linethickness` attribute value.
pub type MathLineThickness = GenericMathLineThickness<LengthPercentage>;
