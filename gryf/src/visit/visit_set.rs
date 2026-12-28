use std::{
    collections::{BTreeSet, HashSet},
    hash::BuildHasher,
    marker::PhantomData,
    ops::{Deref, DerefMut},
};

use fixedbitset::FixedBitSet;

use crate::core::id::{IdType, IntegerIdType};

/// A set of visited vertices or edges.
#[doc(alias = "VisitMap")]
pub trait VisitSet<I: IdType> {
    /// Marks the element as visited.
    ///
    /// Returns `true` when this is the first time the element is visited.
    fn visit(&mut self, id: I) -> bool;

    /// Returns `true` if the element is marked as visited.
    fn is_visited(&self, id: &I) -> bool;

    /// Returns the number of visited elements.
    fn visited_count(&self) -> usize;

    /// Marks the element as not visited.
    ///
    /// Returns `true` when the element was visited before.
    fn unvisit(&mut self, id: &I) -> bool;

    /// Resets the set of visited elements to be empty.
    fn reset_visited(&mut self);
}

impl<I: IdType> VisitSet<I> for BTreeSet<I> {
    fn visit(&mut self, id: I) -> bool {
        self.insert(id)
    }

    fn is_visited(&self, id: &I) -> bool {
        self.contains(id)
    }

    fn visited_count(&self) -> usize {
        self.len()
    }

    fn unvisit(&mut self, id: &I) -> bool {
        self.remove(id)
    }

    fn reset_visited(&mut self) {
        self.clear();
    }
}

impl<I: IdType, S: BuildHasher> VisitSet<I> for HashSet<I, S> {
    fn visit(&mut self, id: I) -> bool {
        self.insert(id)
    }

    fn is_visited(&self, id: &I) -> bool {
        self.contains(id)
    }

    fn visited_count(&self) -> usize {
        self.len()
    }

    fn unvisit(&mut self, id: &I) -> bool {
        self.remove(id)
    }

    fn reset_visited(&mut self) {
        self.clear()
    }
}

impl<I: IntegerIdType> VisitSet<I> for FixedBitSet {
    fn visit(&mut self, id: I) -> bool {
        if self.len() <= id.as_usize() {
            // `grow` takes the new length in bits, so grow to `id + 1` to
            // make the index `id` valid.
            self.grow(id.as_usize() + 1);
        }
        !self.put(id.as_usize())
    }

    fn is_visited(&self, id: &I) -> bool {
        self.contains(id.as_usize())
    }

    fn visited_count(&self) -> usize {
        self.count_ones(0..self.len())
    }

    fn unvisit(&mut self, id: &I) -> bool {
        if self.len() <= id.as_usize() {
            return false;
        }
        let visited = self.contains(id.as_usize());
        self.remove(id.as_usize());
        visited
    }

    fn reset_visited(&mut self) {
        self.clear()
    }
}

impl<I: IntegerIdType> VisitSet<I> for TypedBitSet<I> {
    fn visit(&mut self, id: I) -> bool {
        (**self).visit(id)
    }

    fn is_visited(&self, id: &I) -> bool {
        (**self).is_visited(id)
    }

    fn visited_count(&self) -> usize {
        VisitSet::<I>::visited_count(&**self)
    }

    fn unvisit(&mut self, id: &I) -> bool {
        (**self).unvisit(id)
    }

    fn reset_visited(&mut self) {
        VisitSet::<I>::reset_visited(&mut **self)
    }
}

/// Tiny [`FixedBitSet`] wrapper adding a generic type of the elements the set
/// holds.
pub struct TypedBitSet<T> {
    inner: FixedBitSet,
    ty: PhantomData<T>,
}

impl<T> TypedBitSet<T> {
    /// Creates a new empty bit set.
    pub fn new() -> Self {
        Self {
            inner: FixedBitSet::new(),
            ty: PhantomData,
        }
    }

    /// Creates a new empty bit set with given capacity.
    pub fn with_capacity(capacity: usize) -> Self {
        Self {
            inner: FixedBitSet::with_capacity(capacity),
            ty: PhantomData,
        }
    }
}

impl<T> Default for TypedBitSet<T> {
    fn default() -> Self {
        Self::new()
    }
}

impl<T> Deref for TypedBitSet<T> {
    type Target = FixedBitSet;

    fn deref(&self) -> &Self::Target {
        &self.inner
    }
}

impl<T> DerefMut for TypedBitSet<T> {
    fn deref_mut(&mut self) -> &mut Self::Target {
        &mut self.inner
    }
}

#[cfg(test)]
mod tests {
    use crate::core::id::VertexId;

    use super::*;

    #[test]
    fn fixed_bit_set_visit_beyond_capacity() {
        let mut visited = TypedBitSet::<VertexId>::new();

        // Empty set: visiting id 0 (== len) must grow instead of panicking.
        assert!(visited.visit(VertexId::from(0usize)));
        assert!(!visited.visit(VertexId::from(0usize)));
        assert!(visited.is_visited(&VertexId::from(0usize)));

        // Id beyond current length must grow to id + 1.
        assert!(visited.visit(VertexId::from(5usize)));
        assert!(visited.is_visited(&VertexId::from(5usize)));
        assert_eq!(visited.visited_count(), 2);

        // Unvisiting an id at/above the length is a no-op, not a panic.
        assert!(!visited.unvisit(&VertexId::from(6usize)));
        assert!(!visited.unvisit(&VertexId::from(100usize)));
        assert!(visited.unvisit(&VertexId::from(5usize)));
        assert!(!visited.is_visited(&VertexId::from(5usize)));
    }
}
