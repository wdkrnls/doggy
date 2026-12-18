test_that("basic things work", {
  "a -> b" |> dg_bridge() |> expect_equal("->")
  "apple flour -> apple-pie" |> dg_bridge() |> expect_equal("->")

})

test_that("can read in directed graphs", {
  g = read_dg(c("A -> B", "-- this is a test", "B -> C"))
  expect_equal(sum(g[]), 2)
  expect_equal(igraph::distance_table(g)$res, c(2, 1))
})

test_that("complex node names work", {
  e = c("pecans -> pecan-pie",
        "pie-crust -> pecan-pie",
        "sugar-filling -> pecan-pie",
        "-- this is a test")
  g = read_dg(e)
  expect_equal(names(igraph::adjacent_vertices(g, "pecan-pie", mode = "in")$`pecan-pie`),
               c("pecans", "pie-crust", "sugar-filling"))
})
