use std::rc::Rc;

use crate::value::Value;
use ivy_types::ir::Mutability;
use ivy_types::LocalId;

#[derive(Clone)]
pub struct Slot {
    pub local: LocalId,
    pub value: Value,
    pub mutability: Mutability,
}

/// The locals of one call: what its closure captured, then what the call bound
///
/// A frame has no scopes. The checker gives every binding its own `LocalId`: an inner `let x` is a different local
/// from an outer one and nothing outside a block refers to what the block bound. The one `LocalId` a frame can hold
/// twice is a captured local the call assigns to: the write is a new slot, found first, and the captured slot keeps
/// its value for the closure's next call.
#[derive(Clone, Default)]
pub struct Frame {
    captured: Rc<[Slot]>,
    locals: Vec<Slot>,
}

impl Frame {
    pub fn new(captured: Rc<[Slot]>) -> Self {
        Frame {
            captured,
            locals: Vec::new(),
        }
    }

    pub fn len(&self) -> usize {
        self.locals.len()
    }

    pub fn truncate(&mut self, len: usize) {
        self.locals.truncate(len);
    }

    pub fn bind(&mut self, local: LocalId, value: Value, mutability: Mutability) {
        self.locals.push(Slot {
            local,
            value,
            mutability,
        });
    }

    pub fn get(&self, local: LocalId) -> Option<&Value> {
        self.find(local).map(|slot| &slot.value)
    }

    fn find(&self, local: LocalId) -> Option<&Slot> {
        self.locals
            .iter()
            .rev()
            .chain(self.captured.iter())
            .find(|slot| slot.local == local)
    }

    /// Assigns to a captured local only in this call: a closure doesn't keep writes between calls
    pub fn assign(&mut self, local: LocalId, value: Value) -> Option<Mutability> {
        if let Some(slot) = self.locals.iter_mut().rev().find(|slot| slot.local == local) {
            if slot.mutability == Mutability::Mutable {
                slot.value = value;
            }
            return Some(slot.mutability);
        }
        let mutability = self.find(local)?.mutability;
        if mutability == Mutability::Mutable {
            self.bind(local, value, mutability);
        }
        Some(mutability)
    }

    pub fn captures(&self) -> Rc<[Slot]> {
        if self.locals.is_empty() {
            return self.captured.clone();
        }
        self.locals.iter().rev().chain(self.captured.iter()).cloned().collect()
    }
}
