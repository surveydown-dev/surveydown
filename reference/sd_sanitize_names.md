# Sanitize Names for Survey IDs and Database Columns

Converts arbitrary strings into clean, unique snake_case identifiers
that start with a lowercase ASCII letter and contain only lowercase
ASCII letters, digits, and underscores.

## Usage

``` r
sd_sanitize_names(names)
```

## Arguments

- names:

  Character vector of names or IDs to sanitize.

## Value

A character vector of unique snake_case identifiers.

## Details

The returned names contain only characters that surveydown allows in
question IDs, page IDs, and
[`sd_store_value()`](https://pkg.surveydown.org/reference/sd_store_value.md)
IDs. Accents are dropped (`"café"` becomes `"cafe"`), and a name that
surveydown reserves gets a number (`"session.id"` becomes
`"session_id_2"`). Long names are not shortened: page and question IDs
can have at most 56 characters, and
[`sd_store_value()`](https://pkg.surveydown.org/reference/sd_store_value.md)
IDs at most 63.

## Examples

``` r
sd_sanitize_names(c("var1....low", "q...12", "First Name", "123item"))
#> [1] "var1_low"   "q_12"       "first_name" "x123item"  
```
