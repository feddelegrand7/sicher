# Declaring a typed variable without a value: `x %:% Type`, then `x <- value`

testthat::test_that("a declared variable checks later assignments", {
  x %:% Integer
  testthat::expect_error(x <- "a", "Type error in 'x': Expected integer, got string")
  testthat::expect_error(x <- 42, "got double")
  x <- 42L
  testthat::expect_identical(x, 42L)
  testthat::expect_error(x <- "a", class = "sicher_type_error")
  testthat::expect_identical(x, 42L)
})

testthat::test_that("a declaration is silent and returns the annotation", {
  testthat::expect_invisible(x %:% Integer)
  testthat::expect_s3_class(y %:% Integer, "sicher_typed_annotation")
})

testthat::test_that("reading a declared variable without a value is an error", {
  x %:% Integer
  testthat::expect_error(x, "'x' is declared (integer) but has no value yet", fixed = TRUE)
  # a rejected assignment does not count as a value
  try(x <- "a", silent = TRUE)
  testthat::expect_error(x, "no value yet")

  n %:% Nullable(Integer)
  n <- NULL
  testthat::expect_null(n)
})

testthat::test_that("declarations accept any type", {
  id %:% (Integer | String)
  id <- "a"
  id <- 1L
  testthat::expect_error(id <- TRUE, "Type error")

  user %:% create_list_type(list(name = String))
  testthat::expect_error(user <- list(name = 1), "user\\$name")
  user <- list(name = "Ann")
  testthat::expect_error(user$name <- 1, "user\\$name")

  age %:% Coerce(Integer)
  age <- "30"
  testthat::expect_identical(age, 30L)
})

testthat::test_that("declarations are local to the calling environment", {
  x <- "outer"
  f <- function(value) {
    x %:% Integer
    x <- value
    x
  }
  testthat::expect_identical(f(1L), 1L)
  testthat::expect_error(f("a"), "Type error in 'x'")
  testthat::expect_identical(x, "outer")
})

testthat::test_that("function arguments can be declared", {
  f <- function(n) {
    n %:% Integer
    n
  }
  testthat::expect_identical(f(1L), 1L)
  testthat::expect_error(f("a"), "Type error in 'n'")
})

testthat::test_that("an existing value is checked and kept", {
  x <- 5L
  x %:% Integer
  testthat::expect_identical(x, 5L)
  testthat::expect_error(x <- "a", "Type error")

  y <- "text"
  testthat::expect_error(y %:% Integer, "Type error in 'y'")
  testthat::expect_identical(y, "text")
  y <- 1 # still a regular variable
  testthat::expect_null(type_of(y))
})

testthat::test_that("declaring again replaces the type", {
  x %:% Integer
  x %:% String
  x <- "a"
  testthat::expect_identical(type_of(x), String)
  testthat::expect_error(x %:% Integer, "Type error in 'x'")
  testthat::expect_identical(type_of(x), String)
})

testthat::test_that("readonly variables accept one assignment", {
  k %:% Readonly(Double)
  testthat::expect_error(k <- "a", "Type error")
  k <- 3.14
  testthat::expect_error(k <- 1, "Cannot reassign readonly variable 'k'")
  testthat::expect_identical(k, 3.14)

  # running the script again
  k %:% Readonly(Double)
  testthat::expect_identical(k, 3.14)
  k <- 2.71
  testthat::expect_error(k <- 1, "Cannot reassign")

  # an existing value is final
  z <- 1
  z %:% Readonly(Double)
  testthat::expect_error(z <- 2, "Cannot reassign")
  w %:% Double %<-% 1
  w %:% Readonly(Double)
  testthat::expect_error(w <- 2, "Cannot reassign")
})

testthat::test_that("%<-% does not declare the variable first", {
  x <- 5
  x %:% String %<-% as.character(x)
  testthat::expect_identical(x, "5")
  (x %:% Double) %<-% (as.numeric(x) + 1)
  testthat::expect_identical(x, 6)

  # a failed declaration leaves no variable behind
  try(brand_new %:% Integer %<-% "a", silent = TRUE)
  testthat::expect_false(exists("brand_new", inherits = FALSE))

  # stored annotations still work
  ann <- stored %:% Integer
  ann %<-% 1L
  testthat::expect_identical(stored, 1L)
})

testthat::test_that("declarations follow sicher.mode", {
  withr::with_options(list(sicher.mode = "off"), {
    off_var %:% Integer
    testthat::expect_false(exists("off_var", inherits = FALSE))
    off_var <- "a"
    testthat::expect_identical(off_var, "a")
  })
  withr::with_options(list(sicher.mode = "warn"), {
    warn_var %:% Integer
    testthat::expect_warning(warn_var <- "a", class = "sicher_type_warning")
    testthat::expect_identical(warn_var, "a")
  })
})

testthat::test_that("type_of and untype work without a value", {
  x %:% Readonly(Integer)
  testthat::expect_s3_class(type_of(x), "sicher_readonly")
  testthat::expect_null(untype(x))
  testthat::expect_false(exists("x", inherits = FALSE))
})

testthat::test_that("invalid declarations have clear errors", {
  l <- list()
  testthat::expect_error(l$a %:% Integer, "expects a variable name")
  testthat::expect_error(x %:% "integer", "expects a type on its right")
  testthat::expect_error(x %:% Integer | String, "x %:% (Type1 | Type2)", fixed = TRUE)
  testthat::expect_error(z %:% Integer & Positive, "z %:% (Type1 & Type2)", fixed = TRUE)
})
