# Helpers for directed graphs, given as a named list of each node's edges (a
# character vector of the nodes it uses, possibly named). These are used to
# order the models of a model data frame by the variables they use and model,
# and to resolve the variables a decomposition's components are made from.

# The nodes reached from `nodes` along `edges`, ordered so that every node comes
# after the nodes it uses (a depth-first post-order). Edges from a node are
# followed when `follow(edge_name, edge)` is TRUE, and a cycle is an error
# reported by `on_cycle(path)` with the nodes on the cycle.
graph_reach <- function(edges, nodes, follow = function(name, to) TRUE,
                        on_cycle = abort_graph_cycle) {
  done <- character()
  visit <- function(node, path) {
    if (node %in% path) on_cycle(c(path[match(node, path):length(path)], node))
    if (node %in% done) return()
    to <- edges[[node]]
    for (i in seq_along(to)) {
      if (follow(names2(to)[i], to[[i]])) visit(to[[i]], c(path, node))
    }
    done <<- c(done, node)
  }
  for (node in nodes) visit(node, character())
  done
}

# Every node of the graph, ordered so that each comes after the nodes it uses.
graph_order <- function(edges, on_cycle = abort_graph_cycle) {
  graph_reach(edges, names(edges), on_cycle = on_cycle)
}

# The nodes that no other node uses.
graph_outputs <- function(edges) {
  setdiff(names(edges), unlist(edges, use.names = FALSE))
}

# The leaves reached from `nodes`: nodes without edges of their own (or that
# aren't in the graph), such as the variables an alias is made from.
graph_leaves <- function(edges, nodes) {
  reached <- graph_reach(edges, nodes)
  reached[lengths(edges[reached]) == 0L]
}

# The graph restricted to `nodes`.
graph_subset <- function(edges, nodes) {
  lapply(edges[nodes], function(to) to[to %in% nodes])
}

abort_graph_cycle <- function(path, call = caller_env(2)) {
  abort(sprintf("The graph has a cycle: %s.", paste(path, collapse = " -> ")), call = call)
}
