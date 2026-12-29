use ::petgraph::{
    self as pg,
    graph::{EdgeIndex, Edges, EdgesConnecting, Graph, IndexType, NodeIndex},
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
    id::CompactIdMap,
    marker::Direction,
    props::{Guarantee, MultiEdge},
};

use super::shared::{
    PgEdgeIdsIter, PgEdgeRef, PgEdgeType, PgEdgesIter, PgNeighborsIter, PgVerticesIter,
    pg_check_add_edge, pg_check_add_vertex, pg_connect_vertices, pg_dir,
};

impl<N, E, Ty: PgEdgeType, Ix: IndexType> GraphBase for Graph<N, E, Ty, Ix> {
    type VertexId = NodeIndex<Ix>;
    type EdgeId = EdgeIndex<Ix>;
    type EdgeType = Ty::Gryf;

    fn vertex_count_hint(&self) -> Option<usize> {
        Some(Graph::node_count(self))
    }

    fn edge_count_hint(&self) -> Option<usize> {
        Some(Graph::edge_count(self))
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> Neighbors for Graph<N, E, Ty, Ix> {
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
            edges: Graph::edges_directed(self, *from, pg::Outgoing),
            // petgraph returns all edges of an undirected graph as outgoing.
            incoming: Ty::is_directed().then(|| Graph::edges_directed(self, *from, pg::Incoming)),
            from: *from,
            dir: Direction::Outgoing,
        }
    }

    fn neighbors_directed(&self, from: &Self::VertexId, dir: Direction) -> Self::NeighborsIter<'_> {
        self.vertex(from).expect("vertex does not exist");

        PgNeighborsIter {
            edges: Graph::edges_directed(self, *from, pg_dir(dir)),
            incoming: None,
            from: *from,
            dir,
        }
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> VertexSet for Graph<N, E, Ty, Ix> {
    type VerticesByIdIter<'a>
        = <&'a Self as IntoNodeIdentifiers>::NodeIdentifiers
    where
        Self: 'a;

    fn vertices_by_id(&self) -> Self::VerticesByIdIter<'_> {
        IntoNodeIdentifiers::node_identifiers(self)
    }

    fn vertex_count(&self) -> usize {
        Graph::node_count(self)
    }

    fn vertex_bound(&self) -> usize {
        NodeIndexable::node_bound(self)
    }

    fn contains_vertex(&self, id: &Self::VertexId) -> bool {
        Graph::node_weight(self, *id).is_some()
    }

    fn vertex_id_map(&self) -> CompactIdMap<Self::VertexId> {
        CompactIdMap::isomorphic(Graph::node_count(self))
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> EdgeSet for Graph<N, E, Ty, Ix> {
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
            edges: Graph::edges_connecting(self, *from, *to),
        }
    }

    fn endpoints(&self, id: &Self::EdgeId) -> Option<(Self::VertexId, Self::VertexId)> {
        Graph::edge_endpoints(self, *id)
    }

    fn edge_count(&self) -> usize {
        Graph::edge_count(self)
    }

    fn edge_bound(&self) -> usize {
        EdgeIndexable::edge_bound(self)
    }

    fn contains_edge(&self, id: &Self::EdgeId) -> bool {
        Graph::edge_weight(self, *id).is_some()
    }

    fn edge_id_map(&self) -> CompactIdMap<Self::EdgeId> {
        CompactIdMap::isomorphic(Graph::edge_count(self))
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> GraphRef<N, E> for Graph<N, E, Ty, Ix> {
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
        Graph::node_weight(self, *id)
    }

    fn edge(&self, id: &Self::EdgeId) -> Option<&E> {
        Graph::edge_weight(self, *id)
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> GraphMut<N, E> for Graph<N, E, Ty, Ix> {
    fn vertex_mut(&mut self, id: &Self::VertexId) -> Option<&mut N> {
        Graph::node_weight_mut(self, *id)
    }

    fn edge_mut(&mut self, id: &Self::EdgeId) -> Option<&mut E> {
        Graph::edge_weight_mut(self, *id)
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> GraphAdd<N, E> for Graph<N, E, Ty, Ix> {
    fn try_add_vertex(&mut self, vertex: N) -> Result<Self::VertexId, AddVertexError<N>> {
        let vertex = pg_check_add_vertex(self, vertex)?;
        Ok(Graph::add_node(self, vertex))
    }

    fn try_add_edge(
        &mut self,
        from: &Self::VertexId,
        to: &Self::VertexId,
        edge: E,
    ) -> Result<Self::EdgeId, AddEdgeError<E>> {
        let edge = pg_check_add_edge(self, from, to, edge)?;
        Ok(Graph::add_edge(self, *from, *to, edge))
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> GraphFull<N, E> for Graph<N, E, Ty, Ix> {
    fn remove_vertex(&mut self, id: &Self::VertexId) -> Option<N> {
        Graph::remove_node(self, *id)
    }

    fn remove_edge(&mut self, id: &Self::EdgeId) -> Option<E> {
        Graph::remove_edge(self, *id)
    }

    fn clear(&mut self) {
        Graph::clear(self)
    }

    fn clear_edges(&mut self) {
        Graph::clear_edges(self)
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> MultiEdge for Graph<N, E, Ty, Ix> {}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> Create<N, E> for Graph<N, E, Ty, Ix> {
    fn with_capacity(vertex_capacity: usize, edge_capacity: usize) -> Self {
        Graph::with_capacity(vertex_capacity, edge_capacity)
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> ConnectVertices<N, E> for Graph<N, E, Ty, Ix> {
    fn connect_vertices<F>(&mut self, connect: F)
    where
        F: FnMut(&N, &N) -> Option<E>,
    {
        pg_connect_vertices(self, connect)
    }
}

impl<N, E, Ty: PgEdgeType, Ix: IndexType> Guarantee for Graph<N, E, Ty, Ix> {}

#[cfg(test)]
mod tests {
    use ::petgraph::graph::{DiGraph, UnGraph};

    use crate::storage::tests::*;

    #[test]
    fn basic_undirected() {
        test_basic::<UnGraph<_, _>>();
    }

    #[test]
    fn basic_directed() {
        test_basic::<DiGraph<_, _>>();
    }

    #[test]
    fn multi_undirected() {
        test_multi::<UnGraph<_, _>>();
    }

    #[test]
    fn multi_directed() {
        test_multi::<DiGraph<_, _>>();
    }

    #[test]
    fn connect_vertices_undirected() {
        test_connect_vertices::<UnGraph<_, _>>();
    }

    #[test]
    fn connect_vertices_directed() {
        test_connect_vertices::<DiGraph<_, _>>();
    }

    #[test]
    fn neighbors_edge_cases_undirected() {
        test_neighbors_edge_cases::<UnGraph<_, _>>();
    }

    #[test]
    fn neighbors_edge_cases_directed() {
        test_neighbors_edge_cases::<DiGraph<_, _>>();
    }
}
