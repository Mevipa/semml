test_that("prepare_data() keeps and recodes items", {
  data <- data.frame(a = 1:3, b = c(5, 4, 3), c = 3:1, other = 0)
  out <- prepare_data(data, list(c("a", "b"), "c"), items_to_recode = "b", max_value = 5)

  expect_named(out, c("a", "b", "c"))
  expect_equal(out$a, 1:3)
  expect_equal(out$b, c(1, 2, 3))
  expect_equal(out$c, 3:1)
})

test_that("prepare_data() leaves data unchanged without items to recode", {
  data <- data.frame(a = 1:3, b = 4:6)
  expect_equal(prepare_data(data, list(c("a", "b"))), data)
})

test_that("item_labels() labels items by position within factor and factor position", {
  expect_equal(item_labels(list(c("a", "b"), "c")), c(a = "i1f1", b = "i2f1", c = "i1f2"))
})
