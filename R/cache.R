add_class <- function(x, class_name) {
  check_character(class_name, allow_null = FALSE, allow_na = FALSE)
  class(x) <- c(class_name, class(x))
  return(x)
}

cache <- function(x, container, key) {
  container$.cache[[key]] = x
  return(x)
}

clean_cache <- function(x) {
  rm(list = ls(envir = x$.cache), envir = x$.cache)
}

new_cache <- function(x) {
  x$.cache <- new.env(parent = emptyenv())
  x
}

# The dataset a calculation works on. Under `use_cache = FALSE` it is the
# caller's dataset with a cache private to the calculation in place of the
# environment every copy of the dataset shares: the calculation reads nothing
# cached before it, and the caller's cache keeps its entries, none read and
# none written, while each figure the calculation's tables share is still
# computed once. `clean_cache()` is not used, since it empties the shared
# environment, the caller's own.
with_call_cache <- function(x, use_cache) {
  if (use_cache) x else new_cache(x)
}

get_cached <- function(container, key) {
  if (!is.null(container$.cache) && !is.null(r <- get0(key, envir = container$.cache)))
    return(r)

  return(NULL)
}
