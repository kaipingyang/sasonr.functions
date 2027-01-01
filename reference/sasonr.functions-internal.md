# Internal helpers shared with sasonr

These functions are the internal API the core package imports. They are
exported only because sasonr imports them; they are not a stable user
interface.

## Usage

``` r
signal_error(msg, class, ...)

resignal(cnd)

sasonr_abort(msg, class, line = NULL, col = NULL, token = NULL, ...)

abort_unsupported(msg, line = NULL)

abort_unsupported_construct(msg, line = NULL)

abort_syntax(msg, line = NULL, col = NULL, token = NULL)

abort_runtime(msg, line = NULL, syserr = NULL)

x %||% y

split_trailing_digits(s)

x %|NA|% y

pkg_installed(pkg)

env_append(env, name, value)
```

## Arguments

  - msg:
    
    The message text.

  - class:
    
    Additional condition classes.

  - ...:
    
    Further fields of the condition.

  - cnd:
    
    A condition to signal again.

  - line:
    
    The SAS line, or `NULL`.

  - col:
    
    The column, or `NULL`.

  - token:
    
    The token text, or `NULL`.

  - syserr:
    
    The SYSERR value, or `NULL`.

  - x, y:
    
    The two operands.

  - s:
    
    The format name text.

  - pkg:
    
    The package name.

  - env:
    
    The environment holding a list.

  - name:
    
    The list element name.

  - value:
    
    The value to append or the second operand.

## Value

The helper's result: a condition, a value, or `invisible()`.
