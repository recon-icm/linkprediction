# Checking if 'proxfun' handles argument correctly ------------------------


g <- igraph::make_graph(c(1,2, 1,3, 1,4, 2,4, 1,5, 2,5, 4,5), directed = FALSE)
igraph::V(g)$name <- letters[5:1]

test_that("Wrong vertices sequences throw an error",{
  expect_error(proxfun(g, "cn", v1 = 6))
  expect_error(proxfun(g, "cn", v1 = "f"))
  expect_error(proxfun(g, "cn", v1 = 3:6))
  expect_error(proxfun(g, "cn", v1 = c("a", "c", "f")))
  expect_error(proxfun(g, "cn", v1 = 1, v2 = 6))
  expect_error(proxfun(g, "cn", v1 = 1, v2 = "f"))
})


test_that("Error is thrown for empty network", {
  expect_error( proxfun( igraph::make_empty_graph(n=4, directed=FALSE) ) )
  expect_error( proxfun( igraph::make_empty_graph(n=4, directed=TRUE) ) )
})


test_that("Error is thrown for disconnected networks", {
  expect_error( proxfun(igraph::make_graph(c(1,2, 3,4), directed=FALSE)) )
})

test_that("Error is thrown for directed networks", {
  expect_error(
    proxfun( igraph::make_graph(c(1,2, 2,3, 3,4), directed=TRUE) )
  )
})






# Check if `proxfun` return proper objects --------------------------------

all_methods <- c("act", "act_n", "aa", "cn", "cos", "cos_l",
                 "dist", "hdi", "hpi", "jaccard", "katz", "l",
                 "lhn_local", "lhn_global", "lp", "mf", "pa", "ra",
                 "rwr", "sor")

g <- igraph::make_graph(~ a -- b -- c -- d)

for(m in all_methods) {
  test_that(
    paste("Checking calculating", sQuote(m), sep=" "),
    {
      testthat::expect_is(
        proxfun(g, method=m, value="matrix"),
        "matrix"
        )
      testthat::expect_is(
        proxfun(g, method=m, value="edgelist"),
        "data.frame"
      )
    }
  )
}


# Edge weights have to match the score matrix, including the loops, which igraph
# 3.0.0 reads differently from the diagonal of an adjacency matrix (#39).
for(m in setdiff(all_methods, "act")) { # "act" has infinite scores on diagonal
  test_that(
    paste("Graph weights match the score matrix for", sQuote(m)),
    {
      scores <- proxfun(g, method=m, value="matrix")
      expect_no_warning(
        result <- linkprediction:::coerce_result(scores, "graph", g)
      )
      expect_equal(igraph::V(result)$name, igraph::V(g)$name)
      edges <- igraph::as_edgelist(result, names=FALSE)
      weights <- matrix(0, nrow(scores), ncol(scores))
      weights[edges] <- igraph::E(result)$weight
      weights[edges[, 2:1]] <- igraph::E(result)$weight
      expect_equal(weights, unname(as.matrix(scores)))
    }
  )
}



# Graphs have to be simple ------------------------------------------------

g_loop <- igraph::make_graph(c(1,1, 1,2, 2,3), directed = FALSE)
g_multi <- igraph::make_graph(c(1,2, 1,2, 2,3), directed = FALSE)
g_both <- igraph::make_graph(c(1,1, 1,2, 1,2, 2,3), directed = FALSE)

test_that("Error says why the graph is not simple", {
  expect_error(proxfun(g_loop, "cn"), "it has loops\\. Use")
  expect_error(proxfun(g_multi, "cn"), "it has multiple edges\\. Use")
  expect_error(proxfun(g_both, "cn"), "it has loops and multiple edges\\. Use")
})

test_that("Error is thrown for non-simple graphs for all methods", {
  for(m in all_methods) {
    expect_error(proxfun(g_loop, m), "graph has to be simple", info = m)
    expect_error(proxfun(g_multi, m), "graph has to be simple", info = m)
  }
})

test_that("'ra' works for a simplified graph (#24)", {
  scores <- proxfun(igraph::simplify(g_both), "ra")
  expected <- matrix(0, 3, 3)
  expected[1, 3] <- expected[3, 1] <- 1 / 2
  expect_equal(unname(scores), expected)
})

test_that("Error is thrown for non-simple network objects", {
  skip_if_not_installed("network")
  skip_if_not_installed("intergraph")
  net <- network::network.initialize(3, directed = FALSE, multiple = TRUE)
  network::add.edges(net, tail = c(1, 1, 2), head = c(2, 2, 3))
  expect_error(proxfun(net, "cn"), "it has multiple edges")
})



# Leicht-Holme-Newman global index ----------------------------------------

test_that("'lhn_global' uses the largest eigenvalue (#41)", {
  graphs <- list(
    path = igraph::make_graph(~ a -- b -- c -- d), # bipartite
    ring = igraph::make_ring(5) # not bipartite
  )
  for(graph in graphs) {
    A <- as.matrix(igraph::as_adjacency_matrix(graph))
    lambda <- max(eigen(A, symmetric = TRUE)$values)
    deg <- rowSums(A)
    expected <- solve(diag(nrow(A)) - 0.5 / lambda * A) / outer(deg, deg)
    # A wrong eigenvalue is returned only in some of the calls
    for(i in 1:20) {
      scores <- as.matrix(proxfun(graph, "lhn_global"))
      expect_equal(unname(scores), unname(expected))
    }
  }
})
