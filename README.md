# Functional Graphs

Functional Graphs is a graph library and an interactive terminal application written in Scala 3.
The project was designed as an exercise in applying functional programming principles, so every
part of it favours immutability, pure functions, algebraic data types, pattern matching, generic
code and type classes over imperative constructs.

The work is organised as two `sbt` subprojects. The `core` subproject contains the reusable graph
library together with the graph algorithms, and the `app` subproject contains a ZIO 2 command line
application that is built on top of `core`.

## Project Overview

A graph is a collection of vertices (also called nodes) connected by edges (the links between two
vertices). A graph can be directed, in which case an edge goes from one vertex to another in a
single direction, or undirected, in which case an edge connects two vertices in both directions.
In this project every edge carries a weight, which represents for instance a distance or a cost
between two vertices.

The library is generic, which means that the vertex type is a type parameter `A` rather than a
fixed type. As a consequence the very same code works whether the vertices are character strings,
integers or a custom case class defined by the user.

The project is made of the following components.

1. A graph data structure, exposed through a generic interface `Graph[A]` with two immutable
   implementations, `DirectedGraph` and `UndirectedGraph`.
2. A JSON encoding and decoding facility, built with the `zio-json` library.
3. A GraphViz representation, which produces a textual description of a graph in the DOT language.
4. A set of graph operations, namely depth first search, breadth first search, cycle detection and
   Dijkstra's shortest path algorithm, kept independent of the graph structure.
5. A ZIO 2 application that turns the library into an interactive terminal program modelling a
   European rail network.
