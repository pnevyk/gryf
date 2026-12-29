use ::petgraph::{
    self as pg,
    stable_graph::{EdgeIndex, Edges, EdgesConnecting, IndexType, NodeIndex, StableGraph},
    visit::{
        EdgeIndexable, IntoEdgeReferences, IntoNodeIdentifiers, IntoNodeReferences, NodeIndexable,
    },
};

use crate::core::{
    EdgeSet, GraphAdd, GraphBase, GraphFull, GraphMut, GraphRef, Neighbors, VertexSet,
    base::{NeighborRef, VertexRef},
    connect::ConnectVertices,
    create::Create,
    error::{AddEdgeError, AddVertexError},
    marker::Direction,
    props::{Guarantee, MultiEdge, ReplaceRemoved, StableId},
};

use super::shared::{
    PgEdgeIdsIter, PgEdgeRef, PgEdgeType, PgEdgesIter, PgNeighborsIter, PgVerticesIter,
    pg_check_add_edge, pg_check_add_vertex, pg_connect_vertices, pg_dir,
};

impl<N, E, Ty: PgEdgeType, Ix: IndexType> GraphBase for StableGraph<N, E, Ty, Ix> {
    type VertexId = NodeIndex<Ix>;
    type EdgeId = EdgeIndex<Ix>;
    type EdgeType = Ty::Gryf;

    fn vertex_count_hint(&self) -> Option<usize> {
        Some(StableGraph::node_count(self))
    }

    fn edge_count_hint(&self) -> Option<usize> {
        Some(StableGraph::edge_count(self))
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> Neighbors for StableGraph<N, E, Ty, Ix> {
    type NeighborRef<'a>
        = NeighborRef<Self::VertexId, Self::EdgeId>
    where
        Self: 'a;

    type NeighborsIter<'a>
        = PgNeighborsIter<Edges<'a, E, Ty, Ix>, Ix>
    where
        Self: 'a;

    fn neighbors_undirected(&self, from: &Self::VertexId) -> Self::NeighborsIter<'_> {
        self.vertex(from).expect("vertex does not exist");

        PgNeighborsIter {
            edges: StableGraph::edges_directed(self, *from, pg::Outgoing),
            // petgraph returns all edges of an undirected graph as outgoing.
            incoming: Ty::is_directed()
                .then(|| StableGraph::edges_directed(self, *from, pg::Incoming)),
            from: *from,
            dir: Direction::Outgoing,
        }
    }

    fn neighbors_directed(&self, from: &Self::VertexId, dir: Direction) -> Self::NeighborsIter<'_> {
        self.vertex(from).expect("vertex does not exist");

        PgNeighborsIter {
            edges: StableGraph::edges_directed(self, *from, pg_dir(dir)),
            incoming: None,
            from: *from,
            dir,
        }
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> VertexSet for StableGraph<N, E, Ty, Ix> {
    type VerticesByIdIter<'a>
        = <&'a Self as IntoNodeIdentifiers>::NodeIdentifiers
    where
        Self: 'a;

    fn vertices_by_id(&self) -> Self::VerticesByIdIter<'_> {
        IntoNodeIdentifiers::node_identifiers(self)
    }

    fn vertex_count(&self) -> usize {
        StableGraph::node_count(self)
    }

    fn vertex_bound(&self) -> usize {
        NodeIndexable::node_bound(self)
    }

    fn contains_vertex(&self, id: &Self::VertexId) -> bool {
        StableGraph::node_weight(self, *id).is_some()
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> EdgeSet for StableGraph<N, E, Ty, Ix> {
    type EdgesByIdIter<'a>
        = PgEdgeIdsIter<<&'a Self as IntoEdgeReferences>::EdgeReferences>
    where
        Self: 'a;

    type EdgeIdIter<'a>
        = PgEdgeIdsIter<EdgesConnecting<'a, E, Ty, Ix>>
    where
        Self: 'a;

    fn edges_by_id(&self) -> Self::EdgesByIdIter<'_> {
        PgEdgeIdsIter {
            edges: IntoEdgeReferences::edge_references(self),
        }
    }

    fn edge_id(&self, from: &Self::VertexId, to: &Self::VertexId) -> Self::EdgeIdIter<'_> {
        PgEdgeIdsIter {
            edges: StableGraph::edges_connecting(self, *from, *to),
        }
    }

    fn endpoints(&self, id: &Self::EdgeId) -> Option<(Self::VertexId, Self::VertexId)> {
        StableGraph::edge_endpoints(self, *id)
    }

    fn edge_count(&self) -> usize {
        StableGraph::edge_count(self)
    }

    fn edge_bound(&self) -> usize {
        EdgeIndexable::edge_bound(self)
    }

    fn contains_edge(&self, id: &Self::EdgeId) -> bool {
        StableGraph::edge_weight(self, *id).is_some()
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> GraphRef<N, E> for StableGraph<N, E, Ty, Ix> {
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
        StableGraph::node_weight(self, *id)
    }

    fn edge(&self, id: &Self::EdgeId) -> Option<&E> {
        StableGraph::edge_weight(self, *id)
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> GraphMut<N, E> for StableGraph<N, E, Ty, Ix> {
    fn vertex_mut(&mut self, id: &Self::VertexId) -> Option<&mut N> {
        StableGraph::node_weight_mut(self, *id)
    }

    fn edge_mut(&mut self, id: &Self::EdgeId) -> Option<&mut E> {
        StableGraph::edge_weight_mut(self, *id)
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> GraphAdd<N, E> for StableGraph<N, E, Ty, Ix> {
    fn try_add_vertex(&mut self, vertex: N) -> Result<Self::VertexId, AddVertexError<N>> {
        let vertex = pg_check_add_vertex(self, vertex)?;
        Ok(StableGraph::add_node(self, vertex))
    }

    fn try_add_edge(
        &mut self,
        from: &Self::VertexId,
        to: &Self::VertexId,
        edge: E,
    ) -> Result<Self::EdgeId, AddEdgeError<E>> {
        let edge = pg_check_add_edge(self, from, to, edge)?;
        Ok(StableGraph::add_edge(self, *from, *to, edge))
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> GraphFull<N, E> for StableGraph<N, E, Ty, Ix> {
    fn remove_vertex(&mut self, id: &Self::VertexId) -> Option<N> {
        StableGraph::remove_node(self, *id)
    }

    fn remove_edge(&mut self, id: &Self::EdgeId) -> Option<E> {
        StableGraph::remove_edge(self, *id)
    }

    fn clear(&mut self) {
        StableGraph::clear(self)
    }

    fn clear_edges(&mut self) {
        StableGraph::clear_edges(self)
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> MultiEdge for StableGraph<N, E, Ty, Ix> {}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> Create<N, E> for StableGraph<N, E, Ty, Ix> {
    fn with_capacity(vertex_capacity: usize, edge_capacity: usize) -> Self {
        StableGraph::with_capacity(vertex_capacity, edge_capacity)
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> ConnectVertices<N, E> for StableGraph<N, E, Ty, Ix> {
    fn connect_vertices<F>(&mut self, connect: F)
    where
        F: FnMut(&N, &N) -> Option<E>,
    {
        pg_connect_vertices(self, connect)
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> Guarantee for StableGraph<N, E, Ty, Ix> {}

// petgraph reuses the indices of removed vertices and edges.
impl<N, E, Ty: PgEdgeType, Ix: IndexType> StableId<NodeIndex<Ix>, ReplaceRemoved>
    for StableGraph<N, E, Ty, Ix>
{
}
impl<N, E, Ty: PgEdgeType, Ix: IndexType> StableId<EdgeIndex<Ix>, ReplaceRemoved>
    for StableGraph<N, E, Ty, Ix>
{
}

#[cfg(test)]
mod tests {
    use ::petgraph::stable_graph::{StableDiGraph, StableUnGraph};

    use crate::storage::tests::*;

    #[test]
    fn basic_undirected() {
        test_basic::<StableUnGraph<_, _>>();
    }

    #[test]
    fn basic_directed() {
        test_basic::<StableDiGraph<_, _>>();
    }

    #[test]
    fn multi_undirected() {
        test_multi::<StableUnGraph<_, _>>();
    }

    #[test]
    fn multi_directed() {
        test_multi::<StableDiGraph<_, _>>();
    }

    #[test]
    fn connect_vertices_undirected() {
        test_connect_vertices::<StableUnGraph<_, _>>();
    }

    #[test]
    fn connect_vertices_directed() {
        test_connect_vertices::<StableDiGraph<_, _>>();
    }

    #[test]
    fn neighbors_edge_cases_undirected() {
        test_neighbors_edge_cases::<StableUnGraph<_, _>>();
    }

    #[test]
    fn neighbors_edge_cases_directed() {
        test_neighbors_edge_cases::<StableDiGraph<_, _>>();
    }
}
