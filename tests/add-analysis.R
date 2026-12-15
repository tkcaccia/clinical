library(clinical)

assert_error <- function(expr, pattern) {
  error <- tryCatch({force(expr); NULL}, error = identity)
  stopifnot(inherits(error, "error"), grepl(pattern, conditionMessage(error)))
}

y <- factor(rep(c("BPH", "Cancer"), each = 4))
score <- ordered(c(rep(NA_character_, 4), "6", "7", "8", "9"))
bmi <- c(20, 22, NA, 25, 24, NA, 27, 29)
for (total in c(FALSE, TRUE)) {
  ma <- initialization(y, total.column = total)
  ma <- add_analysis(ma, "Gleason Score", score)
  stopifnot(is.na(attr(categorical.test("Gleason Score", score, y), "p-value")))
  before <- ma@x
  ma <- add_analysis(ma, "BMI", bmi)
  columns <- c("Feature", levels(y), if (total) "Total", "p-value")
  stopifnot(identical(names(ma@x), columns), nrow(ma@x) == nrow(before) + 1L,
            identical(ma@x[seq_len(nrow(before)), ], before), validObject(ma))
  expected <- continuous.test("BMI", bmi, y, total.column = total)
  stopifnot(identical(as.character(unlist(tail(ma@x, 1), use.names = FALSE)),
                      as.character(unlist(expected, use.names = FALSE))))

  # Previously constructed objects can lack a group column or have a different order.
  old <- ma
  old@x <- old@x[, rev(setdiff(names(old@x), "BPH")), drop = FALSE]
  restored <- add_analysis(old, "BMI again", bmi)
  stopifnot(identical(names(restored@x), columns), validObject(restored),
            all(is.na(restored@x$BPH[seq_len(nrow(old@x))])))
  for (column in setdiff(columns, "BPH")) {
    stopifnot(identical(restored@x[[column]][seq_len(nrow(old@x))], old@x[[column]]))
  }

  # Unrelated columns must not silently be discarded.
  bad <- ma
  bad@x$unrelated <- 1
  assert_error(add_analysis(bad, "BMI", bmi), "columns do not match")
}

# Numeric scores restricted to a single pathology group must also append.
ma <- initialization(y)
ma <- add_analysis(ma, "numeric score", c(rep(NA_real_, 4), 6:9))
ma <- add_analysis(ma, "BMI", bmi)
stopifnot(nrow(ma@x) == 2L, validObject(ma))

# Character and logical features are categorical, including partially missing features.
ma <- initialization(y)
ma <- add_analysis(ma, "category", c("a", "b", NA, "a", "b", "b", "a", "a"))
ma <- add_analysis(ma, "flag", c(TRUE, FALSE, NA, TRUE, FALSE, TRUE, FALSE, TRUE))
ma <- add_analysis(ma, "missing", rep(NA_real_, length(y)))
ma <- add_analysis(ma, "constant", rep(1, length(y)))
stopifnot(validObject(ma))
assert_error(add_analysis(ma, "short", bmi[-1]), "same length")
assert_error(add_analysis(ma, "matrix", matrix(bmi)), "vector")
assert_error(add_analysis(ma, "list", as.list(bmi)), "vector")
assert_error(add_analysis(NULL, "BMI", bmi), "clinical.table")

# Preserve the documented mixed categorical/numeric prostate workflow.
data(prostate)
set.seed(123)
ma <- initialization(prostate[, "Hospital"])
for (feature in c("Gender", "Gleason score", "BMI", "Age")) {
  ma <- add_analysis(ma, feature, prostate[, feature])
}
stopifnot(validObject(ma), all(c("Hospital A", "Hospital B") %in% names(ma@x)))

# Character features must not pick up an unrelated global 'temp' from old code.
temp <- data.frame(Feature = "stale global result", unrelated = "old value")
y <- factor(rep(c("BPH", "Cancer"), each = 4))
ma <- initialization(y)
ma <- add_analysis(ma, "Gleason Score", c(NA, NA, NA, NA, "6", "7", "8", "9"))
ma <- add_analysis(ma, "BMI", c(20, 22, NA, 25, 24, NA, 27, 29))
stopifnot(validObject(ma), ncol(ma@x) == 4L,
          !any(ma@x$Feature == "stale global result"))
rm(temp)
