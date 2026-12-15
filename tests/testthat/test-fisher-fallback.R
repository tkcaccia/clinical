# Synthetic counts, unrelated to patient data, that exceed exact-test workspace.
large_table <- matrix(c(100, 1, 50, 60, 20, 90, 50, 80, 30, 1, 99, 70), nrow = 6)
expand_table <- function(t) {
  cells <- which(t > 0, arr.ind = TRUE)
  list(x = factor(rep(cells[, 1], t[cells]), levels = seq_len(nrow(t))),
       y = factor(rep(cells[, 2], t[cells]), levels = seq_len(ncol(t))))
}

test_that("FEXACT failures fall back to a documented reproducible simulation", {
  d <- expand_table(large_table)
  set.seed(123)
  expected <- fisher.test(large_table, simulate.p.value = TRUE, B = 100000L)
  set.seed(123)
  expect_warning(result <- categorical.test("category", d$x, d$y),
                 "Monte Carlo simulation.*100000")
  expect_identical(attr(result, "p-value"), expected$p.value)
  expect_identical(attr(result, "test method"), expected$method)
  set.seed(123)
  ma <- initialization(d$y)
  expect_warning(ma <- add_analysis(ma, "category", d$x), "Monte Carlo")
  expect_true(validObject(ma))
})

test_that("explicit testing options and simulation counts are respected", {
  d <- expand_table(large_table)
  expect_error(categorical.test("category", d$x, d$y, simulate.p.value = FALSE),
               "FEXACT")
  set.seed(1)
  expected <- fisher.test(large_table, simulate.p.value = TRUE, B = 200)
  set.seed(1)
  expect_no_warning(result <- categorical.test("category", d$x, d$y,
                                               simulate.p.value = TRUE, B = 200))
  expect_identical(attr(result, "p-value"), expected$p.value)
  set.seed(1)
  expect_warning(result <- categorical.test("category", d$x, d$y, B = 200),
                 "B = 200")
  expect_identical(attr(result, "p-value"), expected$p.value)
  expect_no_warning(add_analysis(initialization(d$y), "category", d$x,
                                 simulate.p.value = TRUE, B = 200))
  expect_error(categorical.test("category", d$x, d$y, nonsense = TRUE),
               "unused argument")
})

test_that("ordinary exact results and unused-level summaries are preserved", {
  d <- expand_table(matrix(c(3, 2, 1, 4), nrow = 2))
  expected <- fisher.test(table(d$x, d$y))$p.value
  expect_no_warning(result <- categorical.test("category", d$x, d$y))
  expect_identical(attr(result, "p-value"), expected)
  d$x <- factor(d$x, levels = c(levels(d$x), "unused"))
  d$y <- factor(d$y, levels = c(levels(d$y), "empty"))
  expect_no_warning(result <- categorical.test("category", d$x, d$y,
                                               simulate.p.value = TRUE, B = 200))
  expect_true("empty" %in% colnames(result))
  expect_true(any(grepl("unused", result[, "Feature"])))
  expect_true(is.finite(attr(result, "p-value")))
})
