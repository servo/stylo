/* This Source Code Form is subject to the terms of the Mozilla Public
 * License, v. 2.0. If a copy of the MPL was not distributed with this
 * file, You can obtain one at https://mozilla.org/MPL/2.0/. */

//! A nested declarations rule.
//! https://drafts.csswg.org/css-nesting-1/#nested-declarations-rule

use crate::derives::*;
use crate::properties::PropertyDeclarationBlock;
use crate::shared_lock::{
    DeepCloneWithLock, Locked, SharedRwLock, SharedRwLockReadGuard, ToCssWithGuard,
};
use cssparser::SourceLocation;
use malloc_size_of::{MallocSizeOf, MallocSizeOfOps, MallocUnconditionalShallowSizeOf};
use servo_arc::Arc;
use style_traits::CssStringWriter;

/// A nested declarations rule.
#[derive(Clone, Debug, ToShmem)]
pub struct NestedDeclarationsRule {
    /// The declarations.
    pub block: Arc<Locked<PropertyDeclarationBlock>>,
    /// The source position this rule was found at.
    pub source_location: SourceLocation,
}

impl NestedDeclarationsRule {
    /// Measure heap usage.
    pub fn size_of(&self, guard: &SharedRwLockReadGuard, ops: &mut MallocSizeOfOps) -> usize {
        self.block.unconditional_shallow_size_of(ops) + self.block.read_with(guard).size_of(ops)
    }
}

impl DeepCloneWithLock for NestedDeclarationsRule {
    fn deep_clone_with_lock(&self, lock: &SharedRwLock, guard: &SharedRwLockReadGuard) -> Self {
        Self {
            block: Arc::new(lock.wrap(self.block.read_with(guard).clone())),
            source_location: self.source_location,
        }
    }
}

impl ToCssWithGuard for NestedDeclarationsRule {
    fn to_css(
        &self,
        guard: &SharedRwLockReadGuard,
        dest: &mut CssStringWriter,
    ) -> std::fmt::Result {
        self.block.read_with(guard).to_css(dest)
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::properties::{Importance, PropertyDeclaration};
    use crate::stylesheets::CssRule;
    use crate::values::specified::Color;

    #[test]
    fn deep_clone_preserves_independent_declarations() {
        let source_lock = SharedRwLock::new();
        let block = Arc::new(source_lock.wrap(PropertyDeclarationBlock::with_one(
            PropertyDeclaration::BackgroundColor(Color::CurrentColor),
            Importance::Normal,
        )));
        let rule =
            CssRule::NestedDeclarations(Arc::new(source_lock.wrap(NestedDeclarationsRule {
                block: block.clone(),
                source_location: SourceLocation { line: 0, column: 1 },
            })));

        let other_lock = SharedRwLock::new();
        for target_lock in [&other_lock, &source_lock] {
            let cloned_rule = rule.deep_clone_with_lock(target_lock, &source_lock.read());
            let CssRule::NestedDeclarations(cloned_rule) = cloned_rule else {
                panic!("expected a nested declarations rule");
            };
            let cloned_block = cloned_rule.read_with(&target_lock.read()).block.clone();

            assert_eq!(cloned_block.read_with(&target_lock.read()).len(), 1);
            cloned_block.write_with(&mut target_lock.write()).clear();
            assert_eq!(block.read_with(&source_lock.read()).len(), 1);
        }
    }
}
