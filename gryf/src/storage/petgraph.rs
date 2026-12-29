//! Support for using [petgraph](https://docs.rs/petgraph) graphs as storages.
//!
//! This module requires the `petgraph` feature.
//!
//! The following graph types from petgraph are supported as storages:
//!
//! * [`Graph`](::petgraph::graph::Graph)
//! * [`StableGraph`](::petgraph::stable_graph::StableGraph)
//! * [`MatrixGraph`](::petgraph::matrix_graph::MatrixGraph)
//!
//! The performance properties are inherited from the petgraph type.
//!
//! # Examples
//!
//! ```
//! use gryf::{Graph, algo::ShortestPaths};
//! use petgraph::graph::DiGraph;
//!
//! let mut storage = DiGraph::<&str, u32>::new();
//! let a = storage.add_node("a");
//! let b = storage.add_node("b");
//! storage.add_edge(a, b, 3);
//!
//! let mut graph = Graph::new_directed_in(storage);
//! let c = graph.add_vertex("c");
//! graph.add_edge(b, c, 4);
//!
//! let paths = ShortestPaths::on(&graph).run(a).unwrap();
//! assert_eq!(paths[c], 7);
//!
//! // petgraph algorithms still work on the storage.
//! assert!(petgraph::algo::toposort(&*graph, None).is_ok());
//! ```

mod graph;
mod matrix_graph;
mod shared;
mod stable_graph;
