test_that("Comments work", {
  expect_equal(is_bg_comment(c("-- foo", "-- bar", " --baz")), rep(TRUE, 3))
})

test_that("Subcount works", {
  expect_equal(sub_count(c("a -> b -> c", "a - b"), "- "), c(0, 1))
})

test_that("bg statements work", {
  expect_equal(is_bg_statement(c("a -> b*", "a -> b -> c", "foo --> bar", "-- foo", "a* -> b")),
               c(TRUE, FALSE, FALSE, FALSE, TRUE))
})

test_that("Valid bg statements", {
  expect_equal(is_bg_valid(c(" a -- b", "-- a -- b", "a -> b*", "a* -> b", "a: b")),
               c(FALSE, TRUE, TRUE, TRUE, TRUE))
})
