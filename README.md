
<!-- README.md is generated from README.Rmd. Please edit that file -->

# sicher <img src="man/figures/logo.png" align="right" height="139" alt="sicher logo: a kangaroo holding a shield with an R" />

<!-- badges: start -->

[![CRAN
status](https://www.r-pkg.org/badges/version/sicher)](https://CRAN.R-project.org/package=sicher)
[![R-CMD-check](https://github.com/feddelegrand7/sicher/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/feddelegrand7/sicher/actions/workflows/R-CMD-check.yaml)
[![R
badge](https://img.shields.io/badge/Build%20with-♥%20and%20R-blue)](https://github.com/feddelegrand7/sicher)
[![metacran
downloads](https://cranlogs.r-pkg.org/badges/sicher)](https://cran.r-project.org/package=sicher)
[![metacran
downloads](https://cranlogs.r-pkg.org/badges/grand-total/sicher)](https://cran.r-project.org/package=sicher)

<!-- badges: end -->

**sicher** brings types to R. Give a variable, a function or a data set
a type, and R refuses any value that does not fit, with a message that
says what is wrong and where.

*sicher* is German for *safe*, and is pronounced *zee-sher*.

📖 **[Website](https://feddelegrand7.github.io/sicher/)** · 🚀 **[Get
started](https://feddelegrand7.github.io/sicher/get-started.html)** · ▶️
**[Try it in your
browser](https://feddelegrand7.github.io/sicher/playground.html)**

## Installation

``` r
install.packages("sicher")

# or the development version
# install.packages("pak")
pak::pak("feddelegrand7/sicher")
```

## Typed variables

`%:%` gives a variable a type and `%<-%` assigns its value. Every later
assignment is checked:

``` r
library(sicher)

age %:% Numeric %<-% 30
age <- 31
age <- "thirty-two"
#> Error: Type error in 'age': Expected numeric, got string
#> Received: thirty-two
```

You can also declare the type first and assign with a regular `<-`:

``` r
total %:% Numeric
total <- 10
```

## Types you can combine

Start from a basic type (`Integer`, `Double`, `Numeric`, `String`,
`Bool`, `List`, `DataFrame`, `Date`…) and add rules:

``` r
id     %:% Scalar(Integer)         %<-% 7L
score  %:% Between(0, 100)         %<-% 88
status %:% Enum("draft", "live")   %<-% "draft"
key    %:% (String | Integer)      %<-% "a1"
LIMIT  %:% Readonly(Integer)       %<-% 100L

LIMIT <- 200L
#> Error: Cannot reassign readonly variable 'LIMIT'. Remove Readonly() from the type declaration if mutation is needed.
```

## Lists and data frames

Describe the shape of your data once. Errors list every problem with its
location, and suggest a fix for a typo:

``` r
User <- create_list_type(list(
  name  = String,
  email = Optional(String),
  role  = Enum("admin", "editor", "viewer")
))

user %:% User %<-% list(name = "Ada", role = "admin")
user <- list(name = 1, role = "admn")
#> Error: 2 type errors found:
#>   * Type error in 'user$name': Expected string, got double
#>   * Type error in 'user$role': Expected enum["admin", "editor", "viewer"], got string. Did you mean "admin"?
```

`create_dataframe_type()` does the same for the columns of a data frame,
and `ListOf(User)` for a list of users.

## Typed functions

``` r
area <- typed_function(
  function(width, height) width * height,
  params  = list(width = Positive, height = Positive),
  .return = Numeric
)

area(3, 4)
#> [1] 12
area(3, "4")
#> Error: Type error in 'height': Expected positive, got string
#> Received: 4
```

## Validating data

For data you receive, such as JSON, a form or an API response, check the
value without a typed variable:

``` r
res <- safe_parse(list(name = "Ada", email = 42, role = "owner"), User)
res$issues[, c("path", "message")]
#>    path                                                message
#> 1 email                     Expected string | null, got double
#> 2  role Expected enum["admin", "editor", "viewer"], got string
```

`is_type()`, `check_type()`, `parse_as()` and `validate_json()` do the
same with other results.

## Learn more

The [website](https://feddelegrand7.github.io/sicher/) explains the
rest:

- [Types and
  modifiers](https://feddelegrand7.github.io/sicher/guide/types.html):
  every built-in type and rule
- [Lists and data
  frames](https://feddelegrand7.github.io/sicher/guide/lists-and-data-frames.html):
  nested types, `extend()`, `Pick()`, `Partial()`…
- [Validating
  data](https://feddelegrand7.github.io/sicher/guide/validation.html):
  clear errors, defaults and conversions
- [JSON and
  APIs](https://feddelegrand7.github.io/sicher/guide/json-and-apis.html):
  JSON, JSON Schema, API errors and settings
- [Reference](https://feddelegrand7.github.io/sicher/api.html): every
  function on one page

To turn the checks into warnings, or off, set
`options(sicher.mode = "warn")` or `"off"`.

## In your editor

The [sicher extension for VS
Code](https://marketplace.visualstudio.com/items?itemName=feddelegrand7.sicher-vscode)
checks your code as you type: it underlines wrong values, shows types on
hover and completes fields.

## Code of Conduct

Please note that the sicher project is released with a [Contributor Code
of
Conduct](https://contributor-covenant.org/version/2/1/CODE_OF_CONDUCT.html).
By contributing to this project, you agree to abide by its terms.
