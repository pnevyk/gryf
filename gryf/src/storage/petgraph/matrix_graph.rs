use std::{hash::BuildHasher, mem, ops::Range};

use ::petgraph::{
    graph::{IndexType, NodeIndex},
    matrix_graph::{MatrixGraph, Nullable},
    visit::{IntoEdgeReferences, IntoNodeIdentifiers, IntoNodeReferences, NodeIndexable},
};

use crate::core::{
    EdgeSet, GraphAdd, GraphBase, GraphFull, GraphMut, GraphRef, Neighbors, VertexSet,
    base::{NeighborRef, VertexRef},
    connect::ConnectVertices,
    create::Create,
    error::{AddEdgeError, AddEdgeErrorKind, AddVertexError},
    marker::Direction,
    props::{Guarantee, ReplaceRemoved, StableId},
};

use super::shared::{
    PgEdgeIdsIter, PgEdgeRef, PgEdgeType, PgEdgesIter, PgVerticesIter, pg_check_add_vertex,
    pg_connect_vertices,
};

// `MatrixGraph` has no edge indices.
type PgMatrixEdgeId<Ix> = (NodeIndex<Ix>, NodeIndex<Ix>);

// An undirected edge has one ID regardless of the order of its endpoints. The
// order is the same as in petgraph's `edge_references`.
fn pg_matrix_edge_id<Ty: PgEdgeType, Ix: IndexType>(
    from: NodeIndex<Ix>,
    to: NodeIndex<Ix>,
) -> PgMatrixEdgeId<Ix> {
    if Ty::is_directed() || from >= to {
        (from, to)
    } else {
        (to, from)
    }
}

impl<N, E, S: BuildHasher, Ty: PgEdgeType, Null: Nullable<Wrapped = E>, Ix: IndexType> GraphBase
    for MatrixGraph<N, E, S, Ty, Null, Ix>
{
    type VertexId = NodeIndex<Ix>;
    type EdgeId = PgMatrixEdgeId<Ix>;
    type EdgeType = Ty::Gryf;

    fn vertex_count_hint(&self) -> Option<usize> {
        Some(MatrixGraph::node_count(self))
    }

    fn edge_count_hint(&self) -> Option<usize> {
        Some(MatrixGraph::edge_count(self))
    }
}

impl<N, E, S: BuildHasher, Ty: PgEdgeType, Null: Nullable<Wrapped = E>, Ix: IndexType> Neighbors
    for MatrixGraph<N, E, S, Ty, Null, Ix>
{
    type NeighborRef<'a>
        = NeighborRef<Self::VertexId, Self::EdgeId>
    where
        Self: 'a;

    type NeighborsIter<'a>
        = PgMatrixNeighborsIter<'a, Self, Ix>
    where
        Self: 'a;

    fn neighbors_undirected(&self, from: &Self::VertexId) -> Self::NeighborsIter<'_> {
        self.vertex(from).expect("vertex does not exist");

        PgMatrixNeighborsIter {
            graph: self,
            from: *from,
            other: 0..NodeIndexable::node_bound(self),
            dir: Direction::Outgoing,
            then_incoming: Ty::is_directed(),
        }
    }

    fn neighbors_directed(&self, from: &Self::VertexId, dir: Direction) -> Self::NeighborsIter<'_> {
        self.vertex(from).expect("vertex does not exist");

        PgMatrixNeighborsIter {
            graph: self,
            from: *from,
            other: 0..NodeIndexable::node_bound(self),
            dir,
            then_incoming: false,
        }
    }
}

impl<N, E, S: BuildHasher, Ty: PgEdgeType, Null: Nullable<Wrapped = E>, Ix: IndexType> VertexSet
    for MatrixGraph<N, E, S, Ty, Null, Ix>
{
    type VerticesByIdIter<'a>
        = <&'a Self as IntoNodeIdentifiers>::NodeIdentifiers
    where
        Self: 'a;

    fn vertices_by_id(&self) -> Self::VerticesByIdIter<'_> {
        IntoNodeIdentifiers::node_identifiers(self)
    }

    fn vertex_count(&self) -> usize {
        MatrixGraph::node_count(self)
    }

    fn vertex_bound(&self) -> usize {
        NodeIndexable::node_bound(self)
    }

    fn contains_vertex(&self, id: &Self::VertexId) -> bool {
        MatrixGraph::get_node_weight(self, *id).is_some()
    }
}

impl<N, E, S: BuildHasher, Ty: PgEdgeType, Null: Nullable<Wrapped = E>, Ix: IndexType> EdgeSet
    for MatrixGraph<N, E, S, Ty, Null, Ix>
{
    type EdgesByIdIter<'a>
        = PgEdgeIdsIter<<&'a Self as IntoEdgeReferences>::EdgeReferences>
    where
        Self: 'a;

    type EdgeIdIter<'a>
        = std::option::IntoIter<Self::EdgeId>
    where
        Self: 'a;

    fn edges_by_id(&self) -> Self::EdgesByIdIter<'_> {
        PgEdgeIdsIter {
            edges: IntoEdgeReferences::edge_references(self),
        }
    }

    fn edge_id(&self, from: &Self::VertexId, to: &Self::VertexId) -> Self::EdgeIdIter<'_> {
        MatrixGraph::has_edge(self, *from, *to)
            .then(|| pg_matrix_edge_id::<Ty, Ix>(*from, *to))
            .into_iter()
    }

    fn endpoints(&self, id: &Self::EdgeId) -> Option<(Self::VertexId, Self::VertexId)> {
        // The ID is the pair of endpoints, possibly swapped.
        self.edge_id_any(&id.0, &id.1)
    }

    fn edge_count(&self) -> usize {
        MatrixGraph::edge_count(self)
    }

    fn contains_edge(&self, id: &Self::EdgeId) -> bool {
        MatrixGraph::has_edge(self, id.0, id.1)
    }
}

impl<N, E, S: BuildHasher, Ty: PgEdgeType, Null: Nullable<Wrapped = E>, Ix: IndexType>
    GraphRef<N, E> for MatrixGraph<N, E, S, Ty, Null, Ix>
{
    type VertexRef<'a>
        = VertexRef<'a, Self::VertexId, N>
    where
        Self: 'a,
        N: 'a;

    type VerticesIter<'a>
        = PgVerticesIter<<&'a Self as IntoNodeReferences>::NodeReferences>
    where
        Self: 'a,
        N: 'a;

    type EdgeRef<'a>
        = PgEdgeRef<<&'a Self as IntoEdgeReferences>::EdgeRef>
    where
        Self: 'a,
        E: 'a;

    type EdgesIter<'a>
        = PgEdgesIter<<&'a Self as IntoEdgeReferences>::EdgeReferences>
    where
        Self: 'a,
        E: 'a;

    fn vertices(&self) -> Self::VerticesIter<'_> {
        PgVerticesIter {
            vertices: IntoNodeReferences::node_references(self),
        }
    }

    fn edges(&self) -> Self::EdgesIter<'_> {
        PgEdgesIter {
            edges: IntoEdgeReferences::edge_references(self),
        }
    }

    fn vertex(&self, id: &Self::VertexId) -> Option<&N> {
        MatrixGraph::get_node_weight(self, *id)
    }

    fn edge(&self, id: &Self::EdgeId) -> Option<&E> {
        MatrixGraph::get_edge_weight(self, id.0, id.1)
    }
}

impl<N, E, S: BuildHasher, Ty: PgEdgeType, Null: Nullable<Wrapped = E>, Ix: IndexType>
    GraphMut<N, E> for MatrixGraph<N, E, S, Ty, Null, Ix>
{
    fn vertex_mut(&mut self, id: &Self::VertexId) -> Option<&mut N> {
        MatrixGraph::get_node_weight_mut(self, *id)
    }

    fn edge_mut(&mut self, id: &Self::EdgeId) -> Option<&mut E> {
        MatrixGraph::get_edge_weight_mut(self, id.0, id.1)
    }
}

impl<N, E, S: BuildHasher, Ty: PgEdgeType, Null: Nullable<Wrapped = E>, Ix: IndexType>
    GraphAdd<N, E> for MatrixGraph<N, E, S, Ty, Null, Ix>
{
    fn try_add_vertex(&mut self, vertex: N) -> Result<Self::VertexId, AddVertexError<N>> {
        let vertex = pg_check_add_vertex(self, vertex)?;
        Ok(MatrixGraph::add_node(self, vertex))
    }

    fn try_add_edge(
        &mut self,
        from: &Self::VertexId,
        to: &Self::VertexId,
        edge: E,
    ) -> Result<Self::EdgeId, AddEdgeError<E>> {
        if !self.contains_vertex(from) {
            return Err(AddEdgeError::new(edge, AddEdgeErrorKind::TailAbsent));
        }

        if !self.contains_vertex(to) {
            return Err(AddEdgeError::new(edge, AddEdgeErrorKind::HeadAbsent));
        }

        if MatrixGraph::has_edge(self, *from, *to) {
            return Err(AddEdgeError::new(edge, AddEdgeErrorKind::MultiEdge));
        }

        MatrixGraph::add_edge(self, *from, *to, edge);
        Ok(pg_matrix_edge_id::<Ty, Ix>(*from, *to))
    }
}

impl<N, E, S: BuildHasher, Ty: PgEdgeType, Null: Nullable<Wrapped = E>, Ix: IndexType>
    GraphFull<N, E> for MatrixGraph<N, E, S, Ty, Null, Ix>
{
    fn remove_vertex(&mut self, id: &Self::VertexId) -> Option<N> {
        self.vertex(id)?;

        // petgraph's `remove_node` doesn't update the edge count, so remove the
        // edges first.
        for other in (0..NodeIndexable::node_bound(self)).map(NodeIndex::new) {
            MatrixGraph::try_remove_edge(self, *id, other);
            MatrixGraph::try_remove_edge(self, other, *id);
        }

        Some(MatrixGraph::remove_node(self, *id))
    }

    fn remove_edge(&mut self, id: &Self::EdgeId) -> Option<E> {
        MatrixGraph::try_remove_edge(self, id.0, id.1)
    }

    fn clear(&mut self) {
        MatrixGraph::clear(self)
    }
}

impl<N, E, S: BuildHasher + Default, Ty: PgEdgeType, Null: Nullable<Wrapped = E>, Ix: IndexType>
    Create<N, E> for MatrixGraph<N, E, S, Ty, Null, Ix>
{
    fn with_capacity(vertex_capacity: usize, _edge_capacity: usize) -> Self {
        MatrixGraph::with_capacity(vertex_capacity)
    }
}

impl<N, E, S: BuildHasher, Ty: PgEdgeType, Null: Nullable<Wrapped = E>, Ix: IndexType>
    ConnectVertices<N, E> for MatrixGraph<N, E, S, Ty, Null, Ix>
{
    fn connect_vertices<F>(&mut self, connect: F)
    where
        F: FnMut(&N, &N) -> Option<E>,
    {
        pg_connect_vertices(self, connect)
    }
}

impl<N, E, S: BuildHasher, Ty: PgEdgeType, Null: Nullable<Wrapped = E>, Ix: IndexType> Guarantee
    for MatrixGraph<N, E, S, Ty, Null, Ix>
{
}

// petgraph reuses the indices of removed vertices. The ID of a removed edge is
// valid again when its endpoints are reconnected.
impl<N, E, S: BuildHasher, Ty: PgEdgeType, Null: Nullable<Wrapped = E>, Ix: IndexType>
    StableId<NodeIndex<Ix>, ReplaceRemoved> for MatrixGraph<N, E, S, Ty, Null, Ix>
{
}
impl<N, E, S: BuildHasher, Ty: PgEdgeType, Null: Nullable<Wrapped = E>, Ix: IndexType>
    StableId<PgMatrixEdgeId<Ix>, ReplaceRemoved> for MatrixGraph<N, E, S, Ty, Null, Ix>
{
}

// petgraph's `edges_directed` exists only for directed matrices, so this checks
// every possible neighbor.
pub struct PgMatrixNeighborsIter<'a, G, Ix> {
    graph: &'a G,
    from: NodeIndex<Ix>,
    other: Range<usize>,
    dir: Direction,
    // Whether to continue with incoming edges after the outgoing ones, for an
    // undirected walk over a directed graph.
    then_incoming: bool,
}

impl<N, E, S: BuildHasher, Ty: PgEdgeType, Null: Nullable<Wrapped = E>, Ix: IndexType> Iterator
    for PgMatrixNeighborsIter<'_, MatrixGraph<N, E, S, Ty, Null, Ix>, Ix>
{
    type Item = NeighborRef<NodeIndex<Ix>, PgMatrixEdgeId<Ix>>;

    fn next(&mut self) -> Option<Self::Item> {
        loop {
            for id in self.other.by_ref().map(NodeIndex::new) {
                let (from, to) = match self.dir {
                    Direction::Outgoing => (self.from, id),
                    Direction::Incoming => (id, self.from),
                };

                if MatrixGraph::has_edge(self.graph, from, to) {
                    return Some(NeighborRef {
                        id,
                        edge: pg_matrix_edge_id::<Ty, Ix>(from, to),
                        pred: self.from,
                        dir: self.dir,
                    });
                }
            }

            if !mem::take(&mut self.then_incoming) {
                return None;
            }

            self.other = 0..NodeIndexable::node_bound(self.graph);
            self.dir = Direction::Incoming;
        }
    }
}

#[cfg(test)]
mod tests {
    use ::petgraph::matrix_graph::{DiMatrix, UnMatrix};

    use crate::storage::tests::*;

    #[test]
    fn basic_undirected() {
        test_basic::<UnMatrix<_, _>>();
    }

    #[test]
    fn basic_directed() {
        test_basic::<DiMatrix<_, _>>();
    }

    #[test]
    fn connect_vertices_undirected() {
        test_connect_vertices::<UnMatrix<_, _>>();
    }

    #[test]
    fn connect_vertices_directed() {
        test_connect_vertices::<DiMatrix<_, _>>();
    }

    #[test]
    fn neighbors_edge_cases_undirected() {
        test_neighbors_edge_cases::<UnMatrix<_, _>>();
    }

    #[test]
    fn neighbors_edge_cases_directed() {
        test_neighbors_edge_cases::<DiMatrix<_, _>>();
    }
}
