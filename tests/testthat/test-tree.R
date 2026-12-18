test_that("import_tree builds a rooted tree from the serialization format", {
  t <- import_tree("{A{B{F}{J}}{C{D}{E}}}")

  expect_true(igraph::is_igraph(t))
  expect_true(is_tree(t))
  expect_true(is_rooted_tree(t))
})

test_that("tree_root identifies the declared root", {
  t <- import_tree("{A{B{F}{J}}{C{D}{E}}}")
  expect_equal(names(tree_root(t)), "A")
})

test_that("tree_census lists every node in the tree", {
  t <- import_tree("{A{B{F}{J}}{C{D}{E}}}")
  census <- tree_census(t)
  # A, B, F, J, C, D, E = 7 nodes
  expect_equal(nrow(census), 7L)
})

test_that("could_be_tree_serialization recognizes balanced brace strings", {
  expect_true(could_be_tree_serialization("{A{B}{C}}"))
  expect_false(could_be_tree_serialization("{A{B}{C}"))  # unbalanced
})
