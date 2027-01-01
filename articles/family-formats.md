# Formats and informats

``` r
library(sasonr.functions)
```

A format writes a value as text. An informat reads text as a value. The
function layer gives the SAS functions PUT and INPUT as R functions.

| SAS                           | R                                | result                        |
| ----------------------------- | -------------------------------- | ----------------------------- |
| `PUTN(x, '8.2')`              | `sas_fn_putn(x, "8.2")`          | character                     |
| `PUTC(s, '$5.')`              | `sas_fn_putc(s, "$5.")`          | character                     |
| `INPUTN(s, 'comma8.')`        | `sas_fn_inputn(s, "comma8.")`    | numeric                       |
| `INPUTC(s, '$3.')`            | `sas_fn_inputc(s, "$3.")`        | character                     |
| `PUT(x, 8.2)`, `INPUT(s, 8.)` | `sas_fn_put()`, `sas_fn_input()` | the form translated code uses |

## Writing values

``` r
# 8.2 rounds to two decimals, right-aligned in 8 columns
sas_fn_putn(12.345, "8.2")
#> [1] "   12.35"
# "   12.35"
# format 1. rounds 2.5 half away from zero
sas_fn_putn(2.5, "1.")
#> [1] "3"
# "3"
# a value too wide for 8. is written in E notation
sas_fn_putn(1e10, "8.")
#> [1] "    1E10"
# "    1E10"
# DOLLAR10.2: dollar sign, thousands separator, minus sign
sas_fn_putn(-1234.5, "dollar10.2")
#> [1] "$-1,234.50"
# "$-1,234.50"
# $UPCASE3. writes the value in upper case
sas_fn_putc("abc", "$upcase3.")
#> [1] "ABC"
# "ABC"
```

## Reading values

``` r
# without a decimal point in the text, 4.2 places two implied decimals
sas_fn_inputn("1234", "4.2")
#> [1] 12.34
# 12.34
# COMMA8. ignores the thousands separator
sas_fn_inputn("1,234", "comma8.")
#> [1] 1234
# 1234
# COMMA5. reads a value in parentheses as negative
sas_fn_inputn("(12)", "comma5.")
#> [1] -12
# -12
```

## User formats

User formats defined by PROC FORMAT, and the helpers `sas_fmt_factor()`
and `sas_fmt_labelled()`, work with the rest of sasonr. See [Formats and
informats](https://kaipingyang.github.io/sasonr/articles/family-formats.html)
on the sasonr site.
