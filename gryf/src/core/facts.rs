//! Collection of simple utilities for various properties and calculations.

use super::marker::EdgeType;

/// Returns the number of edges in a [complete graph] given the vertex count and
/// directionality.
///
/// [complete graph]: https://en.wikipedia.org/wiki/Complete_graph
///
/// # Examples
///
/// ```
/// use gryf::core::{facts::complete_graph_edge_count, marker::Undirected};
///
/// assert_eq!(complete_graph_edge_count::<Undirected>(5), 10);
/// ```
pub fn complete_graph_edge_count<Ty: EdgeType>(vertex_count: usize) -> usize {
    if Ty::is_directed() {
        vertex_count * vertex_count.saturating_sub(1)
    } else {
        vertex_count * vertex_count.saturating_sub(1) / 2
    }
}

#[cfg(test)]
mod tests {
    use super::super::marker::{Directed, Undirected};
    use super::complete_graph_edge_count;

    #[test]
    fn empty_and_single_vertex_graphs_have_no_edges() {
        assert_eq!(complete_graph_edge_count::<Directed>(0), 0);
        assert_eq!(complete_graph_edge_count::<Undirected>(0), 0);
        assert_eq!(complete_graph_edge_count::<Directed>(1), 0);
        assert_eq!(complete_graph_edge_count::<Undirected>(1), 0);
    }

    #[test]
    fn non_empty_graphs_are_unchanged() {
        assert_eq!(complete_graph_edge_count::<Directed>(5), 20);
        assert_eq!(complete_graph_edge_count::<Undirected>(5), 10);
    }
}
