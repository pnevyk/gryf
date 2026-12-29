use ::petgraph::{
    self as pg,
    graph::{EdgeIndex, IndexType, NodeIndex},
};

use crate::{
    core::{
        EdgeSet, GraphAdd, VertexSet,
        base::{EdgeReference, NeighborRef, VertexRef},
        error::{AddEdgeError, AddEdgeErrorKind, AddVertexError, AddVertexErrorKind},
        id::{IdType, IntegerIdType},
        marker::{self, Direction},
    },
    storage::shared,
};

macro_rules! impl_pg_id {
    ($id:ident) => {
        impl<Ix: IndexType> IdType for $id<Ix> {
            fn sentinel() -> Self {
                $id::end()
            }

            fn is_integer() -> bool {
                true
            }

            fn as_bits(&self) -> u64 {
                self.index() as u64
            }

            fn from_bits(bits: u64) -> Self {
                $id::new(bits as usize)
            }
        }

        impl<Ix: IndexType> IntegerIdType for $id<Ix> {}
    };
}

impl_pg_id!(NodeIndex);
impl_pg_id!(EdgeIndex);

// Maps petgraph's directionality to gryf's, whose `EdgeType` is sealed.
pub trait PgEdgeType: pg::EdgeType {
    type Gryf: marker::EdgeType;
}

impl PgEdgeType for pg::Directed {
    type Gryf = marker::Directed;
}

impl PgEdgeType for pg::Undirected {
    type Gryf = marker::Undirected;
}

pub(super) fn pg_dir(dir: Direction) -> pg::Direction {
    match dir {
        Direction::Outgoing => pg::Outgoing,
        Direction::Incoming => pg::Incoming,
    }
}

// The IDs are stored, because `EdgeReference` returns references to them.
// petgraph returns them by value, so `&self.inner.id()` would be a reference to
// a temporary value.
pub struct PgEdgeRef<R: pg::visit::EdgeRef> {
    inner: R,
    id: R::EdgeId,
    from: R::NodeId,
    to: R::NodeId,
}

impl<R: pg::visit::EdgeRef> PgEdgeRef<R> {
    fn new(edge: R) -> Self {
        Self {
            id: edge.id(),
            from: edge.source(),
            to: edge.target(),
            inner: edge,
        }
    }
}

impl<R: pg::visit::EdgeRef> EdgeReference<R::NodeId, R::EdgeId, R::Weight> for PgEdgeRef<R>
where
    R::NodeId: IdType,
    R::EdgeId: IdType,
{
    fn id(&self) -> &R::EdgeId {
        &self.id
    }

    fn attr(&self) -> &R::Weight {
        self.inner.weight()
    }

    fn from(&self) -> &R::NodeId {
        &self.from
    }

    fn to(&self) -> &R::NodeId {
        &self.to
    }
}

pub struct PgVerticesIter<I> {
    pub(super) vertices: I,
}

impl<'a, N: 'a, Ix: IndexType, I> Iterator for PgVerticesIter<I>
where
    I: Iterator<Item = (NodeIndex<Ix>, &'a N)>,
{
    type Item = VertexRef<'a, NodeIndex<Ix>, N>;

    fn next(&mut self) -> Option<Self::Item> {
        self.vertices
            .next()
            .map(|(id, attr)| VertexRef { id, attr })
    }
}

pub struct PgEdgesIter<I> {
    pub(super) edges: I,
}

impl<R: pg::visit::EdgeRef, I: Iterator<Item = R>> Iterator for PgEdgesIter<I> {
    type Item = PgEdgeRef<R>;

    fn next(&mut self) -> Option<Self::Item> {
        self.edges.next().map(PgEdgeRef::new)
    }
}

pub struct PgEdgeIdsIter<I> {
    pub(super) edges: I,
}

impl<R: pg::visit::EdgeRef, I: Iterator<Item = R>> Iterator for PgEdgeIdsIter<I> {
    type Item = R::EdgeId;

    fn next(&mut self) -> Option<Self::Item> {
        self.edges.next().map(|e| e.id())
    }
}

pub struct PgNeighborsIter<I, Ix> {
    pub(super) edges: I,
    // Edges to continue with after `edges`, for an undirected walk over a
    // directed graph.
    pub(super) incoming: Option<I>,
    pub(super) from: NodeIndex<Ix>,
    pub(super) dir: Direction,
}

impl<Ix: IndexType, R, I: Iterator<Item = R>> Iterator for PgNeighborsIter<I, Ix>
where
    R: pg::visit::EdgeRef<NodeId = NodeIndex<Ix>, EdgeId = EdgeIndex<Ix>>,
{
    type Item = NeighborRef<NodeIndex<Ix>, EdgeIndex<Ix>>;

    fn next(&mut self) -> Option<Self::Item> {
        loop {
            if let Some(e) = self.edges.next() {
                let id = if e.source() == self.from {
                    e.target()
                } else {
                    e.source()
                };

                return Some(NeighborRef {
                    id,
                    edge: e.id(),
                    pred: self.from,
                    dir: self.dir,
                });
            }

            self.edges = self.incoming.take()?;
            self.dir = Direction::Incoming;
        }
    }
}

// petgraph's `try_add_*` drop the attribute on error, so the errors are checked
// before calling petgraph. On success, the attribute is returned.
pub(super) fn pg_check_add_vertex<V, Ix: IndexType, G>(
    graph: &G,
    vertex: V,
) -> Result<V, AddVertexError<V>>
where
    G: VertexSet<VertexId = NodeIndex<Ix>>,
{
    if graph.vertex_count() == NodeIndex::<Ix>::end().index() {
        return Err(AddVertexError::new(
            vertex,
            AddVertexErrorKind::CapacityOverflow,
        ));
    }

    Ok(vertex)
}

pub(super) fn pg_check_add_edge<E, Ix: IndexType, G>(
    graph: &G,
    from: &NodeIndex<Ix>,
    to: &NodeIndex<Ix>,
    edge: E,
) -> Result<E, AddEdgeError<E>>
where
    G: VertexSet<VertexId = NodeIndex<Ix>> + EdgeSet<EdgeId = EdgeIndex<Ix>>,
{
    if !graph.contains_vertex(from) {
        return Err(AddEdgeError::new(edge, AddEdgeErrorKind::TailAbsent));
    }

    if !graph.contains_vertex(to) {
        return Err(AddEdgeError::new(edge, AddEdgeErrorKind::HeadAbsent));
    }

    if graph.edge_count() == EdgeIndex::<Ix>::end().index() {
        return Err(AddEdgeError::new(edge, AddEdgeErrorKind::CapacityOverflow));
    }

    Ok(edge)
}

pub(super) fn pg_connect_vertices<V, E, G: GraphAdd<V, E>>(
    graph: &mut G,
    mut connect: impl FnMut(&V, &V) -> Option<E>,
) where
    G::VertexId: IntegerIdType,
{
    // Indices of removed vertices are skipped, because they have no attribute.
    shared::connect_vertices::<G::EdgeType>(graph.vertex_bound(), |i, j| {
        let (from, to) = (IdType::from_usize(i), IdType::from_usize(j));

        if let (Some(a), Some(b)) = (graph.vertex(&from), graph.vertex(&to))
            && let Some(edge) = connect(a, b)
        {
            graph.add_edge(&from, &to, edge);
        }
    })
}
