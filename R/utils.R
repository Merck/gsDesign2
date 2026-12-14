# %||% was introduced in base R 4.4.0
if (!exists('%||%', baseenv(), inherits = FALSE)) `%||%` <- function(x, y) {
  if (is.null(x)) y else x
}

last_ <- function(x) tail(x, 1)

# append elements from y to x
`%+%` <- function(x, y) {
  # append by names if available, otherwise append by integer indices
  idx <- names(y) %||% seq_along(y)
  for (i in idx) x[[i]] <- c(x[[i]], y[[i]])
  x
}

# add more classes to an object
add_class <- function(x, ...) {
  class(x) <- c(..., class(x))
  x
}

# capitalize initial letters
cap_initial <- function(x) {
  sub("^(.)", "\\U\\1", x, perl = TRUE)
}

# replace elements with values from a named vector `old` (of the form
# `c(old_value = new_value)`)
replace_values <- function(x, map) {
  i <- x %in% names(map)
  x[i] <- map[x[i]]
  x
}

# a shorthand based on replace_values() to rename an object
replace_names <- function(x, ...) {
  names(x) <- replace_values(names(x), ...)
  x
}

# round only if input is numeric and digits is provided
round2 <- function(x, digits, ...) {
  if (is.numeric(x) && !is.na(digits)) round(x, digits, ...) else x
}

# test if it is whole number
is_wholenumber <- function (x, tol = .Machine$double.eps^0.5)  {
  abs(x - round(x)) < tol
}

# a faster version of stats::stepfun() since we don't need to consider interpolation
stepfun2 <- function(x0, y, right = FALSE) {
  x0; y  # avoid lazy evaluation: evaluate right now
  function(x) {
    i <- findInterval(x, x0, left.open = right)
    y[i + 1]
  }
}

# append 0 to the beginning of a vector and calculate (first-order) diff
diff_one <- function(x) diff(c(0, x))

# append a `first` value to the first `n - 1` values in a vector
fastlag <- function(x, first = 0) c(first, head(x, -1))

# a (hierarchical) hash table in which keys are functions, and values are hash
# tables in which keys are lists of function arguments and values are returned
# values of functions
fun_hash <- hashtab()

cache_fun <- function(fun, ...) {
  # obtain the hash table corresponding to `fun`
  if (is.null(h <- gethash(fun_hash, fun))) {
    h <- hashtab()
    sethash(fun_hash, fun, h)
  }
  args <- list(...)
  if (is.null(res <- gethash(h, args))) {
    # only prune before inserting (not on cache hits)
    prune_hash(h)
    res <- fun(...)
    sethash(h, args, res)
  }
  # we can set this option to TRUE to get a report on the cache size
  if (getOption("gsDesign2.cache.report", FALSE)) message(
    "Current cache size: ", format(object.size(fun_hash), units = "auto")
  )
  res
}

# uniroot() that also returns the callback result at the returned root. `fn` is
# called as `fn(x, <fn_pars>)` and `obj()` extracts the scalar to solve. Results
# are stored per evaluated `x`, so the root's result is a lookup, not a re-evaluation.
# `...` goes to uniroot() (e.g., tol, maxiter); formals after `...` need exact names.
uniroot_result <- function(..., fn, obj, interval, fn_pars = list(), extendInt = "no", check.conv = TRUE) {
  store <- new.env(parent = emptyenv())
  key <- function(x) sprintf("%a", x) # exact double key
  g <- function(x) {
    res <- do.call(fn, c(list(x), fn_pars))
    store[[key(x)]] <- res
    obj(res)
  }
  root <- tryCatch(
    uniroot(g, interval, extendInt = extendInt, check.conv = check.conv)$root,
    error = function(e) stop("solution not found (", e$message, ")")
  )
  value <- store[[key(root)]]
  if (is.null(value)) stop("uniroot_result(): root was not evaluated by `fn`")
  list(root = root, value = value)
}

# Prune a hash table when it grows too large. We use a pure entry-count limit
# because object.size() is both slow (~2ms) and wildly inaccurate for our use
# case: it overcounts by ~600x for gs_power_npe entries because it walks into
# shared namespace environments of function arguments. True incremental cost per
# entry is ~3 KB (gs_power_npe) to ~5 KB (ahr), so 1024 entries ≈ 3-5 MB real
# memory — well within acceptable limits for an interactive R session.
prune_hash <- function(h, max_entries = 1024L) {
  if (numhash(h) > max_entries) clrhash(h)
}

# Require exact matching by default when retrieving attributes
attr = function(...) base::attr(..., exact = TRUE)

# get the spending function if it's specified as a string
get_sf <- function(f) {
  if (is.function(f)) f else tryCatch(match.fun(f), error = function(e) {
    # in case gsDesign is not attached (i.e. library(gsDesign)) or the spending
    # function is not imported into gsDesign2 from gsDesign, we will get it from
    # gsDesign's namespace
    getExportedValue('gsDesign', f)
  })
}

# Resize a fixed boundary `par` vector to `n` analyses: extend by repeating its
# last value, or truncate. When gs_update_ahr() adds or deletes analyses, a fixed
# bound (e.g. gs_b() with the -Inf futility vector of an efficacy-only design)
# would otherwise have the wrong length, and gs_power_npe() would read NA for new
# analyses. A spending `par` (a list) carries its own `timing` of the updated
# length, so it is returned unchanged.
# resize_fixed_par(c(-1, -Inf, -Inf), 4)  # c(-1, -Inf, -Inf, -Inf)
# resize_fixed_par(c(-1, -Inf, -Inf), 2)  # c(-1, -Inf)
# resize_fixed_par(list(sf = gsDesign::sfLDOF, total_spend = 0.025), 4)  # unchanged
resize_fixed_par <- function(par, n) {
  if (!is.numeric(par) || length(par) == 0) return(par)
  if (length(par) < n) par <- c(par, rep(par[length(par)], n - length(par)))
  par[seq_len(n)]
}
