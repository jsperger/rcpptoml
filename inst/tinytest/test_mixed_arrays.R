
## arrays must not be coerced to the type of their first element

library(RcppTOML)

arr <- function(txt) parseTOML(paste("x =", txt), fromFile = FALSE)$x

## integer and float mixes become doubles, whatever the order or length
expect_identical(arr("[-3, -0.5]"), c(-3, -0.5))
expect_identical(arr("[-0.5, -3]"), c(-0.5, -3))
expect_identical(arr("[-3, -0.5, -0.25]"), c(-3, -0.5, -0.25))
expect_identical(arr("[1, 2.5, 3, 4]"), c(1, 2.5, 3, 4))
expect_identical(arr("[1, 2, 2.5]"), c(1, 2, 2.5))
expect_identical(arr("[1, inf]"), c(1, Inf))
expect_identical(arr("[[1, 2.5], [1, 2]]"), list(c(1, 2.5), 1:2))

## integers beyond 32 bits survive the promotion to double
expect_identical(arr("[3000000000, 0.5]"), c(3000000000, 0.5))

## homogeneous arrays are unchanged
expect_identical(arr("[1, 2, 3]"), 1:3)
expect_identical(arr("[1.0, 2.5]"), c(1, 2.5))
expect_identical(arr("[true, false]"), c(TRUE, FALSE))
expect_identical(arr("[]"), NULL)

## other mixes remain lists, also when the last two types agree
expect_identical(arr('[1, "a", "b"]'), list(1L, "a", "b"))
expect_identical(arr('[1.5, "2", "x"]'), list(1.5, "2", "x"))
expect_identical(arr("[true, 2, 3]"), list(TRUE, 2L, 3L))
expect_identical(arr("[1, 2.5, true]"), list(1L, 2.5, TRUE))
