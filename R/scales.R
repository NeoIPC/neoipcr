# The bin of a gestational age in days: its completed week, as the NeoIPC Core
# Protocol counts gestational age and sets its limit for inclusion (below 32
# weeks, up to 31 + 6), so that a bin holds the infants of one week and none
# from either side of such a limit.
ga7 <- function(x) {
  # The middle of the completed week, so a record at 25 + 4 days sits at 178.5,
  # at the middle of its 25th completed week rather than a week boundary.
  7 * (x %/% 7) + 3.5
}

# The 50 g bin of a birth weight, centred on a multiple of 50 g, so that the
# 1500 g bin holds 1475 to 1524 g. Recorded birth weights heap around the
# boundaries that reimbursement draws, on the side that pays more: a bin that
# is centred on such a boundary holds the infants of both sides and evens the
# heap out, where one that began there would show it as a step.
bw50 <- function(x, as_factor = TRUE) {
  m <- floor((x-25)/50)*50+50
  if(!as_factor)
    return(m)

  # No finite midpoints (empty or all-NA input) — seq() below needs a finite range.
  if(!any(is.finite(m)))
    return(ordered(m))

  lb <- m-25
  ub <- m+24
  ordered(
    m,
    levels = seq(min(m, na.rm = TRUE), max(m, na.rm = TRUE), 50),
    labels = paste0(format(seq(min(lb, na.rm = TRUE), max(lb, na.rm = TRUE), 50))," g - ",format(seq(min(ub, na.rm = TRUE), max(ub, na.rm = TRUE), 50))," g"))
}

bw125 <- function(x, as_factor = TRUE) {
  m <- floor((x-63)/125)*125+125
  if(!as_factor)
    return(m)

  # No finite midpoints (empty or all-NA input) — seq() below needs a finite range.
  if(!any(is.finite(m)))
    return(ordered(m))

  lb <- m-62
  ub <- m+62
  ordered(
    m,
    levels = seq(min(m, na.rm = TRUE), max(m, na.rm = TRUE), 125),
    labels = paste0(format(seq(min(lb, na.rm = TRUE), max(lb, na.rm = TRUE), 125))," g - ",format(seq(min(ub, na.rm = TRUE), max(ub, na.rm = TRUE), 125))," g"))
}

bw250 <- function(x, as_factor = TRUE) {
  m <- floor((x-125)/250)*250+250
  if(!as_factor)
    return(m)

  # No finite midpoints (empty or all-NA input) — seq() below needs a finite range.
  if(!any(is.finite(m)))
    return(ordered(m))

  lb <- m-125
  ub <- m+124
  ordered(
    m,
    levels = seq(min(m, na.rm = TRUE), max(m, na.rm = TRUE), 250),
    labels = paste0(format(seq(min(lb, na.rm = TRUE), max(lb, na.rm = TRUE), 250))," g - ",format(seq(min(ub, na.rm = TRUE), max(ub, na.rm = TRUE), 250))," g"))
}

bw500 <- function(x, as_factor = TRUE) {
  m <- as.integer(x/500)*500+250
  if(!as_factor)
    return(m)

  # No finite midpoints (empty or all-NA input) — seq() below needs a finite range.
  if(!any(is.finite(m)))
    return(ordered(m))

  lb <- m-250
  ub <- m+249
  ordered(
    m,
    levels = seq(min(m, na.rm = TRUE), max(m, na.rm = TRUE), 500),
    labels = paste0(format(seq(min(lb, na.rm = TRUE), max(lb, na.rm = TRUE), 500))," g - ",format(seq(min(ub, na.rm = TRUE), max(ub, na.rm = TRUE), 500))," g"))
}
