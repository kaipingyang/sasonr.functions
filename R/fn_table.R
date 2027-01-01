# The function signature table (spec 04 section 4.7): the type of the result,
# the minimum and maximum number of arguments and the length of a character
# result of each function.  The analyser, the macro processor (%SYSFUNC) and
# PROC SQL read it; the function-layer files add the functions they define
# below.  Part of the function layer (the core table moved out of analyze.R
# unchanged).

fn_spec <- function(type, min, max = min, len = NA) {
  list(type = type, min = min, max = max, len = len)
}

fn_table <- list(
  sum = fn_spec("num", 1, Inf),
  n = fn_spec("num", 1, Inf),
  nmiss = fn_spec("num", 1, Inf),
  mean = fn_spec("num", 1, Inf),
  min = fn_spec("num", 1, Inf),
  max = fn_spec("num", 1, Inf),
  round = fn_spec("num", 1, 2),
  mod = fn_spec("num", 2),
  int = fn_spec("num", 1),
  abs = fn_spec("num", 1),
  floor = fn_spec("num", 1),
  ceil = fn_spec("num", 1),
  sqrt = fn_spec("num", 1),
  exp = fn_spec("num", 1),
  log = fn_spec("num", 1),
  log10 = fn_spec("num", 1),
  sign = fn_spec("num", 1),
  missing = fn_spec("num", 1),
  coalesce = fn_spec("num", 1, Inf),
  mdy = fn_spec("num", 3),
  year = fn_spec("num", 1),
  month = fn_spec("num", 1),
  day = fn_spec("num", 1),
  qtr = fn_spec("num", 1),
  weekday = fn_spec("num", 1),
  today = fn_spec("num", 0),
  date = fn_spec("num", 0),
  datepart = fn_spec("num", 1),
  timepart = fn_spec("num", 1),
  hour = fn_spec("num", 1),
  minute = fn_spec("num", 1),
  second = fn_spec("num", 1),
  hms = fn_spec("num", 3),
  intck = fn_spec("num", 3),
  intnx = fn_spec("num", 3, 4),
  index = fn_spec("num", 2),
  indexc = fn_spec("num", 2, Inf),
  length = fn_spec("num", 1),
  lengthn = fn_spec("num", 1),
  cats = fn_spec("char", 1, Inf, 200L),
  catt = fn_spec("char", 1, Inf, 200L),
  cat = fn_spec("char", 1, Inf, 200L),
  catx = fn_spec("char", 2, Inf, 200L),
  trim = fn_spec("char", 1, 1, "arg"),
  trimn = fn_spec("char", 1, 1, "arg"),
  strip = fn_spec("char", 1, 1, "arg"),
  left = fn_spec("char", 1, 1, "arg"),
  right = fn_spec("char", 1, 1, "arg"),
  upcase = fn_spec("char", 1, 1, "arg"),
  lowcase = fn_spec("char", 1, 1, "arg"),
  propcase = fn_spec("char", 1, 1, "arg"),
  reverse = fn_spec("char", 1, 1, "arg"),
  substr = fn_spec("char", 2, 3, "arg"),
  ksubstr = fn_spec("char", 2, 3, "arg"),
  scan = fn_spec("char", 2, 3, 200L),
  compress = fn_spec("char", 1, 2, "arg"),
  tranwrd = fn_spec("char", 3, 3, 200L),
  translate = fn_spec("char", 3, 3, "arg"),
  coalescec = fn_spec("char", 1, Inf, 200L)
)

fn_table <- utils::modifyList(
  fn_table,
  list(
    substrn = fn_spec("char", 2, 3, "arg"),
    char = fn_spec("char", 2, 2, 1L),
    first = fn_spec("char", 1, 1, 1L),
    compbl = fn_spec("char", 1, 1, "arg"),
    compress = fn_spec("char", 1, 3, "arg"),
    exist = fn_spec("num", 1, 2),
    find = fn_spec("num", 2, 4),
    findc = fn_spec("num", 2, 4),
    findw = fn_spec("num", 2, 5),
    indexw = fn_spec("num", 2, 3),
    verify = fn_spec("num", 2, Inf),
    count = fn_spec("num", 2, 3),
    countc = fn_spec("num", 2, 3),
    countw = fn_spec("num", 1, 3),
    scan = fn_spec("char", 2, 4, "arg"),
    transtrn = fn_spec("char", 3, 3, 200L),
    translate = fn_spec("char", 3, Inf, "arg"),
    propcase = fn_spec("char", 1, 2, "arg"),
    lengthc = fn_spec("num", 1),
    lengthm = fn_spec("num", 1),
    "repeat" = fn_spec("char", 2, 2, 200L),
    quote = fn_spec("char", 1, 2, 200L),
    dequote = fn_spec("char", 1, 1, "arg"),
    anyalpha = fn_spec("num", 1, 2),
    anydigit = fn_spec("num", 1, 2),
    anyalnum = fn_spec("num", 1, 2),
    anyspace = fn_spec("num", 1, 2),
    anypunct = fn_spec("num", 1, 2),
    anyupper = fn_spec("num", 1, 2),
    anylower = fn_spec("num", 1, 2),
    notalpha = fn_spec("num", 1, 2),
    notdigit = fn_spec("num", 1, 2),
    notalnum = fn_spec("num", 1, 2),
    notspace = fn_spec("num", 1, 2),
    notupper = fn_spec("num", 1, 2),
    notlower = fn_spec("num", 1, 2),
    notpunct = fn_spec("num", 1, 2),
    anyprint = fn_spec("num", 1, 2),
    notprint = fn_spec("num", 1, 2),
    klength = fn_spec("num", 1),
    byte = fn_spec("char", 1, 1, 1L),
    rank = fn_spec("num", 1),
    ifc = fn_spec("char", 3, 4, 200L),
    ifn = fn_spec("num", 3, 4),
    choosec = fn_spec("char", 2, Inf, 200L),
    choosen = fn_spec("num", 2, Inf),
    whichc = fn_spec("num", 2, Inf),
    whichn = fn_spec("num", 2, Inf),
    compare = fn_spec("num", 2, 3),
    symget = fn_spec("char", 1, 1, 200L),
    prxparse = fn_spec("num", 1),
    prxmatch = fn_spec("num", 2),
    prxchange = fn_spec("char", 3, 3, 200L),
    rounde = fn_spec("num", 1, 2),
    roundz = fn_spec("num", 1, 2),
    intz = fn_spec("num", 1),
    floorz = fn_spec("num", 1),
    ceilz = fn_spec("num", 1),
    modz = fn_spec("num", 2),
    log2 = fn_spec("num", 1),
    median = fn_spec("num", 1, Inf),
    std = fn_spec("num", 1, Inf),
    var = fn_spec("num", 1, Inf),
    stderr = fn_spec("num", 1, Inf),
    cv = fn_spec("num", 1, Inf),
    range = fn_spec("num", 1, Inf),
    css = fn_spec("num", 1, Inf),
    uss = fn_spec("num", 1, Inf),
    geomean = fn_spec("num", 1, Inf),
    harmean = fn_spec("num", 1, Inf),
    skewness = fn_spec("num", 1, Inf),
    kurtosis = fn_spec("num", 1, Inf),
    largest = fn_spec("num", 2, Inf),
    smallest = fn_spec("num", 2, Inf),
    ordinal = fn_spec("num", 2, Inf),
    cmiss = fn_spec("num", 1, Inf),
    fact = fn_spec("num", 1),
    comb = fn_spec("num", 2),
    perm = fn_spec("num", 1, 2),
    gamma = fn_spec("num", 1),
    lgamma = fn_spec("num", 1),
    beta = fn_spec("num", 2),
    logbeta = fn_spec("num", 2),
    gcd = fn_spec("num", 1, Inf),
    lcm = fn_spec("num", 1, Inf),
    divide = fn_spec("num", 2),
    sin = fn_spec("num", 1),
    cos = fn_spec("num", 1),
    tan = fn_spec("num", 1),
    arsin = fn_spec("num", 1),
    arcos = fn_spec("num", 1),
    atan = fn_spec("num", 1),
    atan2 = fn_spec("num", 2),
    sinh = fn_spec("num", 1),
    cosh = fn_spec("num", 1),
    tanh = fn_spec("num", 1),
    constant = fn_spec("num", 1, 2),
    probnorm = fn_spec("num", 1),
    probit = fn_spec("num", 1),
    probt = fn_spec("num", 2, 3),
    probchi = fn_spec("num", 2, 3),
    probf = fn_spec("num", 3, 4),
    tinv = fn_spec("num", 2, 3),
    cinv = fn_spec("num", 2, 3),
    finv = fn_spec("num", 3, 4),
    probbnml = fn_spec("num", 3),
    poisson = fn_spec("num", 2),
    cdf = fn_spec("num", 2, 6),
    sdf = fn_spec("num", 2, 6),
    pdf = fn_spec("num", 2, 6),
    quantile = fn_spec("num", 2, 6),
    logpdf = fn_spec("num", 2, 6),
    logcdf = fn_spec("num", 2, 6),
    logsdf = fn_spec("num", 2, 6),
    dhms = fn_spec("num", 4),
    datetime = fn_spec("num", 0),
    time = fn_spec("num", 0),
    juldate = fn_spec("num", 1),
    juldate7 = fn_spec("num", 1),
    datejul = fn_spec("num", 1),
    week = fn_spec("num", 1, 2),
    datdif = fn_spec("num", 3),
    yrdif = fn_spec("num", 2, 3),
    intck = fn_spec("num", 3, 4),
    intnx = fn_spec("num", 3, 4),
    put = fn_spec("char", 1, 1, "fmt"),
    input = fn_spec("num", 1, 1),
    putn = fn_spec("char", 2, 4, 200L),
    putc = fn_spec("char", 2, 3, "arg"),
    inputn = fn_spec("num", 2, 4),
    inputc = fn_spec("char", 2, 3, 200L),
    vname = fn_spec("char", 1, 1, 200L),
    vlength = fn_spec("num", 1),
    vtype = fn_spec("char", 1, 1, 1L),
    vlabel = fn_spec("char", 1, 1, 200L),
    vformat = fn_spec("char", 1, 1, 200L),
    vformatn = fn_spec("char", 1, 1, 200L),
    vformatw = fn_spec("num", 1),
    vformatd = fn_spec("num", 1),
    vvalue = fn_spec("char", 1, 1, 200L),
    vinformat = fn_spec("char", 1, 1, 200L),
    lbound = fn_spec("num", 1, 2),
    hbound = fn_spec("num", 1, 2),
    missing = fn_spec("num", 1)
  )
)
# Argument types of functions that convert mismatched arguments (see
# convert_fn_args()).
fn_arg_types <- list(
  substr = c("char", "num", "num"),
  ksubstr = c("char", "num", "num"),
  scan = c("char", "num", "char", "char"),
  compress = c("char", "char", "char"),
  index = c("char", "char"),
  round = c("num", "num"),
  intnx = c("char", "num", "num", "char"),
  intck = c("char", "num", "num", "char"),
  catx = "char"
)
# Functions whose maximum number of arguments is the SAS maximum (more is a
# compile-time error, ERROR 72-185, rather than an unimplemented option).
fn_max_exact <- c("substr", "scan", "compress", "index", "round", "intnx", "intck")

fn_table <- utils::modifyList(
  fn_table,
  list(cvt_n2c = fn_spec("char", 1, 2, 12L), cvt_c2n = fn_spec("num", 1, 2))
)
# Functions whose arguments can be invalid (data error, _ERROR_ = 1).
# fmt: skip
err_fns <- c(
  "substr", "ksubstr", "sqrt", "exp", "log", "log10", "log2", "mod", "modz", "mdy", "input",
  "inputn", "fact", "gamma", "arsin", "arcos", "intck", "intnx", "symget", "scan", "round",
  "rounde", "roundz", "catx", "cat", "cats", "catt", "cvt_c2n", "prxparse", "prxmatch", "prxchange",
  "band", "bor", "bxor", "bnot", "blshift", "brshift", "mean"
)

# Functions that take a variable reference rather than a value.
var_info_fns <- c(
  "vname",
  "vlength",
  "vtype",
  "vlabel",
  "vformat",
  "vformatn",
  "vformatw",
  "vformatd",
  "vinformat",
  "vvalue"
)
fn_table <- utils::modifyList(
  fn_table,
  list(
    band = fn_spec("num", 2),
    bor = fn_spec("num", 2),
    bxor = fn_spec("num", 2),
    bnot = fn_spec("num", 1),
    blshift = fn_spec("num", 2),
    brshift = fn_spec("num", 2),
    collate = fn_spec("char", 1, 3, 200L),
    nvalid = fn_spec("num", 1, 2),
    pctl = fn_spec("num", 2, Inf)
  )
)

# The PROC SQL helper functions of sql_runtime.R (SQLCASE, SQLINLIST, SQLLIKE,
# SQLMONOTONIC), added last as before
fn_table <- utils::modifyList(
  fn_table,
  list(
    sqlcase = fn_spec("num", 3, Inf),
    sqlinlist = fn_spec("num", 2, Inf),
    sqllike = fn_spec("num", 2, 3),
    sqlmonotonic = fn_spec("num", 0)
  )
)

# Return type and length of a function call from its name and argument types
# (`arg_types`: list of list(type, len) values, the first one used for length
# when `len` is "arg"). One table for DATA step `expr_type()` and SQL type
# inference (spec 29 section 5.4 and A1 review). `put`, `input` and LAG/DIF
# have argument or format context and are handled by their callers before
# calling this table.
fn_result_type <- function(name, arg_types = list()) {
  num <- list(type = "num", len = 8L)
  spec <- fn_table[[name]]
  if (is.null(spec) || spec$type == "num") {
    return(num)
  }
  if (identical(spec$len, "arg")) {
    if (!length(arg_types) || is.null(arg_types[[1L]]) || !is.list(arg_types[[1L]])) {
      abort_syntax(
        paste0("function ", toupper(name), " result length needs the first argument type"),
        NULL
      )
    }
    a <- arg_types[[1L]]
    return(list(
      type = "char",
      len = if (a$type == "char") {
        a$len
      } else if (name == "substrn") {
        8L
      } else {
        12L
      }
    ))
  }
  list(type = "char", len = spec$len)
}

# The working length of a character expression (the length of the result a
# function returns before it is stored), as opposed to the length a new
# variable gets (expr_type()), for `use` "lengthm" (LENGTHM) or "put" (PUT
# with a format's default width): "max" for a result of 32767 bytes (REPEAT,
# CATS, CATX, TRANWRD; QUOTE for LENGTHM; UPCASE of REPEAT; for LENGTHM a
# REPEAT followed by a quoted string), "unknown" where the working length is
# not known (other functions with a default length of 200, any other use of
# such a result), "plain" otherwise (the length of expr_type()).
chr_buf_kind <- function(e, use = c("lengthm", "put")) {
  use <- match.arg(use)
  max_fns <- c("repeat", "cats", "catx", "tranwrd", if (use == "lengthm") "quote")
  is_call <- function(x, nm) identical(x$node, "call") && x$name %in% nm
  stack <- vector("list", 64L)
  vals <- vector("list", 64L)
  top <- 1L
  vtop <- 0L
  stack[1L] <- list(list(e = e, ch = NULL, i = 1L))
  while (top > 0L) {
    fr <- stack[[top]]
    x <- fr$e
    if (is.null(fr$ch)) {
      kids <- if (!is.list(x) || is.null(x$node)) {
        NULL
      } else if (identical(x$node, "binary") && identical(x$op, "||")) {
        list(x$lhs, x$rhs)
      } else if (
        identical(x$node, "call") &&
          !(x$name %in% max_fns) &&
          !(identical(x$name, "upcase") &&
            length(x$args) == 1L &&
            is_call(x$args[[1L]], "repeat"))
      ) {
        x$args
      } else {
        NULL
      }
      fr$ch <- kids
      fr$i <- 1L
      if (is.null(kids)) {
        res <- if (is.list(x) && identical(x$node, "call")) "max" else "plain"
        vtop <- vtop + 1L
        if (vtop > length(vals)) {
          length(vals) <- 2L * vtop
        }
        vals[vtop] <- list(res)
        stack[top] <- list(NULL)
        top <- top - 1L
        next
      }
      stack[top] <- list(fr)
    }
    if (fr$i <= length(fr$ch)) {
      k <- fr$i
      fr$i <- k + 1L
      stack[top] <- list(fr)
      child <- fr$ch[[k]]
      if (top == length(stack)) {
        length(stack) <- 2L * top
      }
      top <- top + 1L
      stack[top] <- list(list(e = child, ch = NULL, i = 1L))
      next
    }
    nch <- length(fr$ch)
    cvals <- vals[(vtop - nch + 1L):vtop]
    vtop <- vtop - nch
    if (identical(x$node, "binary") && identical(x$op, "||")) {
      special <- use == "lengthm" &&
        is_call(x$lhs, "repeat") &&
        identical(x$rhs$node, "str")
      res <- if (special) {
        "max"
      } else if (identical(cvals[[1L]], "plain") && identical(cvals[[2L]], "plain")) {
        "plain"
      } else {
        "unknown"
      }
    } else {
      ks <- unlist(cvals, use.names = FALSE)
      spec <- fn_table[[x$name]]
      res <- if (any(ks != "plain")) {
        "unknown"
      } else if (
        !is.null(spec) && identical(spec$type, "char") && is.numeric(spec$len) && spec$len >= 200
      ) {
        "unknown"
      } else {
        "plain"
      }
    }
    vtop <- vtop + 1L
    if (vtop > length(vals)) {
      length(vals) <- 2L * vtop
    }
    vals[vtop] <- list(res)
    stack[top] <- list(NULL)
    top <- top - 1L
  }
  vals[[vtop]]
}
