# Disclosure-control tests for the SSI rate's minimum cell. A cell's counts
# here are per-department surgical procedures of the cell's denominator, after
# the exclusions of the rate definition have left. The fixtures keep the
# arithmetic of the table true: the groups' procedures add up to the overall
# row's department by department, and a group's strata and remainder add up to
# the group — the tables the import produces.

test_that("ssi_cell_class opens a cell that meets all four conditions", {
  expect_equal(neoipcr:::ssi_cell_class(c(8, 5, 3)), "open")
})

test_that("ssi_cell_class opens a cell at exactly sixteen procedures", {
  expect_equal(neoipcr:::ssi_cell_class(c(8, 4, 4)), "open")
})

test_that("ssi_cell_class lets the largest department hold exactly half", {
  expect_equal(neoipcr:::ssi_cell_class(c(8, 4, 2, 2)), "open")
})

test_that("ssi_cell_class shows the p% rule first bites at 22 procedures", {
  # The spec notes the p% rule withholds no cell the other conditions pass
  # below 22 procedures. 11, 10, and 1 from 3 departments is the smallest case
  # where it can bite: the largest holds 11, so the third's 1 is below 10%. At
  # 21 the largest is at most 10, so any third department clears the 10%.
  expect_equal(neoipcr:::ssi_cell_class(c(11, 10, 1)), "below")
  expect_equal(neoipcr:::ssi_cell_class(c(10, 10, 1)), "open")
})

test_that("ssi_cell_class calls fifteen procedures below the minimum", {
  expect_equal(neoipcr:::ssi_cell_class(c(5, 5, 5)), "below")
})

test_that("ssi_cell_class calls a cell of two departments below the minimum", {
  # At least 3 departments contribute, whatever the total.
  expect_equal(neoipcr:::ssi_cell_class(c(10, 8)), "below")
})

test_that("ssi_cell_class refuses a department above half of the cell", {
  # 9 of 17 is above half; 17 clears 16 and three departments contribute.
  expect_equal(neoipcr:::ssi_cell_class(c(9, 4, 4)), "below")
})

test_that("ssi_cell_class applies the p% rule to the departments beyond the two largest", {
  # 11, 10, 1: the third department's 1 is below 10% of the largest's 11.
  expect_equal(neoipcr:::ssi_cell_class(c(11, 10, 1)), "below")
  # 11, 10, 2: the third department's 2 clears 10% of the largest's 11.
  expect_equal(neoipcr:::ssi_cell_class(c(11, 10, 2)), "open")
})

test_that("ssi_cell_class calls a cell without a procedure empty", {
  expect_equal(neoipcr:::ssi_cell_class(c(0, 0)), "empty")
  expect_equal(neoipcr:::ssi_cell_class(numeric(0)), "empty")
})

test_that("ssi_cell_class refuses counts that are not counts", {
  expect_error(neoipcr:::ssi_cell_class(c(8, NA, 3)), "count",
               class = "neoipcr_ssi_min_cell_count")
  expect_error(neoipcr:::ssi_cell_class(c(8, -1, 3)), "count",
               class = "neoipcr_ssi_min_cell_count")
  expect_error(neoipcr:::ssi_cell_class(c(8.5, 4, 4)), "count",
               class = "neoipcr_ssi_min_cell_count")
})

# --- the decision over one table -------------------------------------------------

# A row frame as the decision takes it: one row per table row, per-department
# procedure counts in long form.
rows_of <- function(...) {
  parts <- list(...)
  row_names <- names(parts)
  do.call(
    rbind,
    Map(
      function(row, row_name) {
        before <- if (is.null(row$before)) row$counts else row$before
        data.frame(
          row = row_name,
          kind = row$kind,
          parent = if (is.null(row$parent)) NA_character_ else row$parent,
          order = row$order,
          department = names(row$counts),
          procedures = as.numeric(unlist(row$counts)),
          procedures_before_exclusions = as.numeric(unlist(before)),
          stringsAsFactors = FALSE)
      },
      parts,
      row_names))
}

# Sum per-department counts across rows, aligning on department names, so a
# parent's counts are exactly the department-wise sum of its children's. Each
# fixture uses it to build a partition the import can produce — a group's
# procedures are its strata and remainder, and the groups' are the overall row's
# — and to build input, never an expectation.
.ssi_sum_counts <- function(counts_list) {
  nm <- unique(unlist(lapply(counts_list, names)))
  out <- stats::setNames(integer(length(nm)), nm)
  for (v in counts_list) {
    shared <- intersect(names(out), names(v))
    out[shared] <- out[shared] + as.integer(v[shared])
  }
  out
}

# The reference fixture: overall (24, 12, 12, 8), the department-wise sum of the
# groups g1 (6, 3, 3, 2), g2 (8, 4, 3, 1), g3 (10, 5, 6, 5) and g4 (0, 0, 0, 0).
open_overall <- list(kind = "overall", order = 0,
                     counts = c(a = 24, b = 12, c = 12, d = 8))

test_that("the decision opens a table whose every cell meets the minimum", {
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 9, b = 4, c = 3, d = 2)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 15, b = 8, c = 9, d = 6))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_true(all(out$status %in% c("printed")))
  expect_false(any(out$is_pool))
})

test_that("the decision withholds an overall row below the minimum, and the depths ride with it", {
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 8, b = 5, c = 2))),
    rows_of(
      d_superficial = list(kind = "depth", parent = "overall", order = 1,
                           counts = c(a = 8, b = 5, c = 2))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "overall"], "withheld")
  # Each depth holds the overall row's procedures as its own denominator, so it
  # cannot split from the overall row and rides a withheld one into withholding.
  expect_equal(out$status[out$row == "d_superficial"], "withheld")
})

test_that("the decision prints the depths beside an open overall row", {
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(d1 = list(kind = "depth", parent = "overall", order = 1,
                      counts = c(a = 24, b = 12, c = 12, d = 8))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "d1"], "printed")
})

test_that("a withheld overall row withholds an open group beside it, not only its depths", {
  # The overall row fails the department test on its own dominant department
  # while an open group sits beneath it. A printed group would give the withheld
  # overall row's SSIs back less the rest, so the whole table below the overall
  # row is withheld, an open group among it.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 16, b = 5, c = 5))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 6, b = 5, c = 5)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 10, b = 0, c = 0))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "overall"], "withheld")
  expect_equal(out$status[out$row == "g1"], "withheld")
  expect_equal(out$status[out$row == "g2"], "withheld")
})

test_that("a withheld overall row leaves a cell with no procedure empty, not withheld", {
  # A cell with no procedure is empty, not suppressed (§13.10.4: an empty cell
  # counts as no suppressed cell, shows 0 procedures and no rate). Withholding the
  # rows beneath a withheld overall row takes down only those that would otherwise
  # print, so an empty group keeps its empty status rather than a withheld one.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 16, b = 5, c = 5))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 16, b = 5, c = 5)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 0, b = 0, c = 0))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "overall"], "withheld")
  expect_equal(out$status[out$row == "g1"], "withheld")
  expect_equal(out$status[out$row == "g2"], "empty")
})

test_that("the cascade tests each total on its own, so a printed group cannot shield an exposed one", {
  # g1 is below the minimum; the pool would hold every group and so forms none,
  # leaving g2 printed. g2's own stratum and remainder are below and withheld,
  # and together they meet the minimum — but they meet it as g2's total, not as a
  # shield for g1, whose exposure runs along the overall row to g2's printed cell.
  # A union taken over the withheld cells of unrelated totals lets one total's
  # withheld cells hide another total's exposure, so each total is tested against
  # its own topmost withheld cells. g1's exposure then runs along the overall row
  # to g2's printed cell, and the cascade withholds g2, the printed group that
  # would give g1 back.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 13, b = 9, c = 8))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 4, b = 3, c = 2)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 9, b = 6, c = 6)),
      s1 = list(kind = "stratum", parent = "g2", order = 1,
                counts = c(a = 3, b = 2, c = 2)),
      rem = list(kind = "remainder", parent = "g2", order = 9,
                 counts = c(a = 6, b = 4, c = 4))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "overall"], "printed")
  expect_equal(out$status[out$row == "g1"], "withheld")
  expect_equal(out$status[out$row == "g2"], "withheld")
})

test_that("a lone group below the minimum withholds the whole block", {
  # The pool holds every group with procedures, so it prints no row of its
  # own; the overall row equals the group and cannot print above withheld
  # counts; the depths ride the overall row.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 8, b = 4, c = 3))),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 8, b = 4, c = 3))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(unique(out$status), "withheld")
  expect_false(any(out$is_pool))
})

test_that("the pool takes the meeting partner with the fewest procedures, ties by the group order", {
  # Below-minimum g1 and g4 start the pool together; their sum is still below;
  # g2 and g3 are each a meeting partner at 16 procedures: the tie goes by the
  # group order, so g2 joins first and the pool activates before reaching g3.
  gs <- list(
    g1 = list(kind = "group", parent = "overall", order = 1,
              counts = c(a = 4, b = 2, c = 2)),
    g3 = list(kind = "group", parent = "overall", order = 3,
              counts = c(a = 6, b = 4, c = 4, d = 2)),
    g2 = list(kind = "group", parent = "overall", order = 2,
              counts = c(a = 6, b = 4, c = 4, d = 2)),
    g4 = list(kind = "group", parent = "overall", order = 4,
              counts = c(a = 3, b = 1, c = 1)))
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = .ssi_sum_counts(lapply(gs, `[[`, "counts")))),
    do.call(rows_of, gs))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_setequal(out$row[out$is_pool], c("g1", "g2", "g4"))
  expect_equal(out$status[out$row == "overall"], "printed")
})

test_that("the pool starts with every below-minimum group, however late its order", {
  gs <- list(
    g1 = list(kind = "group", parent = "overall", order = 1,
              counts = c(a = 4, b = 2, c = 2)),
    g2 = list(kind = "group", parent = "overall", order = 2,
              counts = c(a = 5, b = 6, c = 6)),
    g3 = list(kind = "group", parent = "overall", order = 3,
              counts = c(a = 8, b = 5, c = 5, d = 4)),
    g4 = list(kind = "group", parent = "overall", order = 4,
              counts = c(a = 3, b = 1, c = 1)))
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = .ssi_sum_counts(lapply(gs, `[[`, "counts")))),
    do.call(rows_of, gs))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  # Both below-minimum groups (g1 and g4) start in the pool together; g2 is
  # the meeting partner with the fewest procedures.
  expect_setequal(out$row[out$is_pool], c("g1", "g2", "g4"))
  expect_equal(out$status[out$row == "overall"], "printed")
})

test_that("every below-minimum group joins the pool that reaches the minimum", {
  # Two groups sit below the minimum; the pool of the two alone still misses
  # it, and a meeting partner closes the gap.
  gs <- list(
    g1 = list(kind = "group", parent = "overall", order = 1,
              counts = c(a = 3, b = 2, c = 1)),
    g2 = list(kind = "group", parent = "overall", order = 2,
              counts = c(a = 3, b = 2, c = 1)),
    g3 = list(kind = "group", parent = "overall", order = 3,
              counts = c(a = 7, b = 5, c = 3, d = 2)),
    g4 = list(kind = "group", parent = "overall", order = 4,
              counts = c(a = 8, b = 5, c = 5, d = 4)))
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = .ssi_sum_counts(lapply(gs, `[[`, "counts")))),
    do.call(rows_of, gs))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_setequal(out$row[out$is_pool], c("g1", "g2", "g3"))
})

test_that("a pooled group shows no strata and no remainder footnote", {
  gs <- list(
    g1 = list(kind = "group", parent = "overall", order = 1,
              counts = c(a = 6, b = 3, c = 3, d = 2)),
    g2 = list(kind = "group", parent = "overall", order = 2,
              counts = c(a = 2, b = 4, c = 4, d = 2)),
    g3 = list(kind = "group", parent = "overall", order = 3,
              counts = c(a = 12, b = 5, c = 5, d = 4)))
  # g1's one stratum holds all of g1, so g1 is its stratum's sum.
  s1 <- list(kind = "stratum", parent = "g1", order = 1,
             counts = c(a = 6, b = 3, c = 3, d = 2))
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = .ssi_sum_counts(lapply(gs, `[[`, "counts")))),
    do.call(rows_of, c(gs, list(s1 = s1))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_setequal(out$row[out$is_pool], c("g1", "g2"))
  # The pool replaces the group rows, strata included.
  expect_true(all(out$status[out$row %in% c("g1", "s1", "g2")] == "pooled"))
  expect_equal(out$status[out$row == "overall"], "printed")
})

test_that("the decision withholds a below-minimum stratum and its group's footnote", {
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 14, b = 10, c = 8, d = 6))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 8, b = 4, c = 3, d = 1)),
      s1 = list(kind = "stratum", parent = "g1", order = 1,
                counts = c(a = 3, b = 2, c = 1, d = 0)),
      rem = list(kind = "remainder", parent = "g1", order = 9,
                 counts = c(a = 5, b = 2, c = 2, d = 1)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 6, b = 6, c = 5, d = 5))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "s1"], "withheld")
  # A stratum withheld carries the remainder's footnote away with it, and the
  # remainder counts among the withheld cells.
  expect_equal(out$status[out$row == "rem"], "withheld")
  expect_false(out$shows_footnote[out$row == "rem"])
  expect_equal(out$status[out$row == "g1"], "printed")
  expect_equal(out$status[out$row == "g2"], "printed")
})

test_that("an empty remainder shows no footnote beside an open stratum", {
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 14, b = 10, c = 8, d = 6))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 8, b = 4, c = 3, d = 1)),
      s1 = list(kind = "stratum", parent = "g1", order = 1,
                counts = c(a = 8, b = 4, c = 3, d = 1)),
      rem = list(kind = "remainder", parent = "g1", order = 9,
                 counts = c(a = 0, b = 0)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 6, b = 6, c = 5, d = 5))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "rem"], "empty")
  expect_false(out$shows_footnote[out$row == "rem"])
})

test_that("the remainder footnote prints when the remainder meets the minimum and no stratum is withheld", {
  # s1 is open (no stratum withheld); rem meets the minimum: its footnote
  # number shows.
  s1 <- list(kind = "stratum", parent = "g1", order = 1,
             counts = c(a = 7, b = 5, c = 4, d = 3))
  rem <- list(kind = "remainder", parent = "g1", order = 9,
              counts = c(a = 7, b = 6, c = 5, d = 4))
  # g1 is the sum of its stratum and remainder; the overall row, of g1 and g2.
  g1 <- list(kind = "group", parent = "overall", order = 1,
             counts = .ssi_sum_counts(list(s1$counts, rem$counts)))
  g2 <- list(kind = "group", parent = "overall", order = 2,
             counts = c(a = 8, b = 6, c = 6, d = 6))
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = .ssi_sum_counts(list(g1$counts, g2$counts)))),
    do.call(rows_of, list(g1 = g1, s1 = s1, rem = rem, g2 = g2)))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "rem"], "printed")
  expect_true(out$shows_footnote[out$row == "rem"])
})

test_that("a remainder below the minimum is withheld and draws the open stratum in to meet it", {
  # The remainder, with no stratum below beside it, misses the minimum on its
  # own; it starts the withholding and draws s1 in until the withheld cells
  # meet the minimum together — a remainder below the minimum is a governed cell.
  s1 <- list(kind = "stratum", parent = "g1", order = 1,
             counts = c(a = 7, b = 5, c = 4, d = 3))
  rem <- list(kind = "remainder", parent = "g1", order = 9,
              counts = c(a = 2, b = 2, c = 1, d = 1))
  # g1 is the sum of its stratum and remainder; the overall row, of g1 and g2.
  g1 <- list(kind = "group", parent = "overall", order = 1,
             counts = .ssi_sum_counts(list(s1$counts, rem$counts)))
  g2 <- list(kind = "group", parent = "overall", order = 2,
             counts = c(a = 8, b = 6, c = 6, d = 6))
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = .ssi_sum_counts(list(g1$counts, g2$counts)))),
    do.call(rows_of, list(g1 = g1, s1 = s1, rem = rem, g2 = g2)))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "rem"], "withheld")
  expect_equal(out$status[out$row == "s1"], "withheld")
  expect_equal(out$status[out$row == "g1"], "printed")
})

test_that("a group row with no stratum rows prints without a footnote of its own", {
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 24, b = 12, c = 12, d = 8))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "g1"], "printed")
  expect_false(any(out$shows_footnote))
})

test_that("withheld strata grow by the meeting stratum with the fewest procedures", {
  # s3 sits below the minimum; the withheld cells miss the minimum together,
  # and s2 is the meeting stratum with the fewest procedures: the rule takes
  # s2, not s1.
  s1 <- list(kind = "stratum", parent = "g1", order = 1,
             counts = c(a = 8, b = 6, c = 5, d = 3))
  s2 <- list(kind = "stratum", parent = "g1", order = 2,
             counts = c(a = 6, b = 5, c = 3, d = 2))
  s3 <- list(kind = "stratum", parent = "g1", order = 3,
             counts = c(a = 3, b = 2, c = 2, d = 1))
  # g1 is all of its three strata; the overall row is g1 and g2.
  g1 <- list(kind = "group", parent = "overall", order = 1,
             counts = .ssi_sum_counts(list(s1$counts, s2$counts, s3$counts)))
  g2 <- list(kind = "group", parent = "overall", order = 2,
             counts = c(a = 6, b = 3, c = 4, d = 3))
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = .ssi_sum_counts(list(g1$counts, g2$counts)))),
    do.call(rows_of, list(g1 = g1, s1 = s1, s2 = s2, s3 = s3, g2 = g2)))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  withheld <- out$row[out$status == "withheld"]
  expect_setequal(withheld, c("s2", "s3"))
  # The withheld cells meet the minimum together, so nothing leaves the rest
  # of the table.
  expect_equal(out$status[out$row == "s1"], "printed")
  expect_equal(out$status[out$row == "overall"], "printed")
  expect_equal(out$status[out$row == "g1"], "printed")
})

test_that("the cascade withholds a printed group when the pool holds all and the withheld cells miss the minimum", {
  # One group below the minimum (g1) and one open group (g2): the pool takes
  # g2 as its meeting partner and holds every group with procedures, so it
  # does not activate. g1 stays withheld; the cascade sees that g1's union is
  # below the minimum and the overall row still prints g2: a printed total
  # minus g2 would give g1 back. The cascade takes g2 to close the gap.
  gs <- list(
    g1 = list(kind = "group", parent = "overall", order = 1,
              counts = c(a = 5, b = 3, c = 3)),
    g2 = list(kind = "group", parent = "overall", order = 2,
              counts = c(a = 8, b = 4, c = 3, d = 3)))
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = .ssi_sum_counts(lapply(gs, `[[`, "counts")))),
    do.call(rows_of, gs))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  withheld <- out$row[out$status == "withheld"]
  expect_setequal(withheld, c("g1", "g2"))
  expect_equal(out$status[out$row == "overall"], "printed")
})

test_that("the cascade skips when the pool holds all and the withheld cells already meet the minimum", {
  # Three below-minimum groups whose pool union is open: the pool holds every
  # group with procedures so it does not activate; the cascade finds the
  # global union of withheld cells open and breaks without taking anything.
  gs <- list(
    g1 = list(kind = "group", parent = "overall", order = 1,
              counts = c(a = 5, b = 3, c = 3)),
    g2 = list(kind = "group", parent = "overall", order = 2,
              counts = c(a = 8, b = 4, c = 3)),
    g3 = list(kind = "group", parent = "overall", order = 3,
              counts = c(a = 4, b = 3, c = 3, d = 3)))
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = .ssi_sum_counts(lapply(gs, `[[`, "counts")))),
    do.call(rows_of, gs))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  withheld <- out$row[out$status == "withheld"]
  expect_setequal(withheld, c("g1", "g2", "g3"))
  expect_equal(out$status[out$row == "overall"], "printed")
  expect_false(any(out$is_pool))
})

test_that("the cascade stops where the overall row has no printed sibling left", {
  # All groups are below the minimum and the pool holds them all without
  # reaching the minimum: nothing activates. The cascade finds no printed
  # children at the overall row and stops: all groups are withheld, the
  # overall row prints because its own cell is open.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 15, b = 9, c = 8))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 7, b = 4, c = 3)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 4, b = 3, c = 3)),
      g3 = list(kind = "group", parent = "overall", order = 3,
                counts = c(a = 4, b = 2, c = 2))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  withheld <- out$row[out$status == "withheld"]
  expect_setequal(withheld, c("g1", "g2", "g3"))
  expect_equal(out$status[out$row == "overall"], "printed")
})

test_that("an empty overall row shows 0 and withholds nothing", {
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 0, b = 0))),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 0, b = 0))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(unique(out$status), "empty")
  expect_false(any(out$is_pool))
})

test_that("the decision prints every meeting group beside an open overall row", {
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 24, b = 12, c = 12, d = 8))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(unique(out$status), "printed")
})

test_that("the decision refuses rows without counts that are counts, naming the cell", {
  rows <- rows_of(overall = list(kind = "overall", order = 0,
                                 counts = c(a = NA, b = 10)))
  expect_error(neoipcr:::decide_ssi_disclosure(rows), "cell `overall`",
               class = "neoipcr_ssi_min_cell_count")
})

test_that("the decision refuses a row frame without an overall row", {
  rows <- rows_of(
    g1 = list(kind = "group", parent = "overall", order = 1,
              counts = c(a = 8, b = 5, c = 3)))
  rows$parent <- NA
  expect_error(neoipcr:::decide_ssi_disclosure(rows), "overall",
               class = "neoipcr_ssi_min_overall")
})

test_that("the decision refuses a row frame without the required columns", {
  rows <- data.frame(row = "overall", kind = "overall",
                     stringsAsFactors = FALSE)
  expect_error(neoipcr:::decide_ssi_disclosure(rows), "columns",
               class = "neoipcr_ssi_min_rows")
})

test_that("a cell whose procedures all left is withheld and the cascade closes the overall row over it", {
  # g2 had procedures before the exclusions but none remain: a cell below the
  # minimum, not empty. Its SSIs present at surgery would give back the
  # difference between the open overall row and g1, so the cascade takes g1 too.
  rows <- rbind(
    # The overall row's before-exclusions count carries the 5 procedures of
    # department a that g2 later lost, so the before column partitions too.
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 24, b = 12, c = 12, d = 8),
                           before = c(a = 29, b = 12, c = 12, d = 8))),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 24, b = 12, c = 12, d = 8))),
    rows_of(g2 = list(kind = "group", parent = "overall", order = 2,
                      counts = c(a = 0), before = c(a = 5))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_setequal(out$row[out$status == "withheld"], c("g1", "g2"))
  expect_equal(out$status[out$row == "overall"], "printed")
})

test_that("a withheld stratum does not suppress its empty remainder", {
  # s0 keeps g1 open; a group whose only stratum were the below-minimum s1 would
  # itself fall below the minimum, which the import could not produce. s0 stands
  # apart from what this test checks: that the empty remainder is not suppressed.
  s0 <- list(kind = "stratum", parent = "g1", order = 1,
             counts = c(a = 8, b = 4, c = 4, d = 4))
  s1 <- list(kind = "stratum", parent = "g1", order = 2,
             counts = c(a = 3, b = 2, c = 1, d = 0))
  rem <- list(kind = "remainder", parent = "g1", order = 9,
              counts = c(a = 0, b = 0))
  g1 <- list(kind = "group", parent = "overall", order = 1,
             counts = .ssi_sum_counts(list(s0$counts, s1$counts, rem$counts)))
  g2 <- list(kind = "group", parent = "overall", order = 2,
             counts = c(a = 6, b = 6, c = 5, d = 5))
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = .ssi_sum_counts(list(g1$counts, g2$counts)))),
    do.call(rows_of, list(g1 = g1, s0 = s0, s1 = s1, rem = rem, g2 = g2)))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "s1"], "withheld")
  expect_equal(out$status[out$row == "rem"], "empty")
})

test_that("two below-minimum strata start the withheld set together and grow", {
  s1 <- list(kind = "stratum", parent = "g1", order = 1,
             counts = c(a = 3, b = 2, c = 1, d = 0))
  s2 <- list(kind = "stratum", parent = "g1", order = 2,
             counts = c(a = 4, b = 3, c = 2, d = 0))
  s3 <- list(kind = "stratum", parent = "g1", order = 3,
             counts = c(a = 7, b = 4, c = 4, d = 4))
  g1 <- list(kind = "group", parent = "overall", order = 1,
             counts = .ssi_sum_counts(list(s1$counts, s2$counts, s3$counts)))
  g2 <- list(kind = "group", parent = "overall", order = 2,
             counts = c(a = 6, b = 3, c = 4, d = 3))
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = .ssi_sum_counts(list(g1$counts, g2$counts)))),
    do.call(rows_of, list(g1 = g1, s1 = s1, s2 = s2, s3 = s3, g2 = g2)))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_setequal(out$row[out$status == "withheld"], c("s1", "s2", "s3"))
  expect_equal(out$status[out$row == "g1"], "printed")
})

test_that("the pool exhausts when no partner would close the gap", {
  # All groups are below and their pooled sum still misses the minimum: the
  # loop picks by fewest procedures until no candidate remains.
  # The groups cover departments a, b, c only; deriving the overall row as their
  # sum drops the department d that stood in the reference overall row and in no
  # group, which keeps what this test checks — the pool exhausting.
  gs <- list(
    g1 = list(kind = "group", parent = "overall", order = 1,
              counts = c(a = 3, b = 1, c = 1)),
    g2 = list(kind = "group", parent = "overall", order = 2,
              counts = c(a = 2, b = 2, c = 1)),
    g3 = list(kind = "group", parent = "overall", order = 3,
              counts = c(a = 3, b = 2, c = 1)))
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = .ssi_sum_counts(lapply(gs, `[[`, "counts")))),
    do.call(rows_of, gs))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  # Pool holds every group with procedures → prints no row of its own.
  withheld <- out$row[out$status == "withheld"]
  expect_setequal(withheld, c("g1", "g2", "g3"))
  expect_false(any(out$is_pool))
})

test_that("ssi_pick_to_meet prefers the lower order when none meets and totals tie", {
  agg <- c(a = 5, b = 3, c = 3)
  c1 <- c(a = 4, b = 2, c = 1)
  c2 <- c(a = 3, b = 2, c = 2)
  result <- neoipcr:::ssi_pick_to_meet(
    agg, c("row_c1", "row_c2"), c(2L, 1L), list(c1, c2))
  expect_equal(result, "row_c2")
})

test_that("ssi_union_of_counts handles fully disjoint department sets", {
  result <- neoipcr:::ssi_union_of_counts(list(
    c(a = 5, b = 3),
    c(c = 7, d = 4)))
  expect_equal(as.integer(result[c("a", "b", "c", "d")]), c(5L, 3L, 7L, 4L))
})

test_that("the decision refuses a depth whose procedures differ from the overall row's", {
  # Each depth uses the overall row's procedures as its own denominator (§13.10.2),
  # so a depth whose counts differ from the overall row's is not the table's
  # split by depth but a miscount, refused by name like a partition that does not
  # add up. A real table has no depth empty or smaller beside a full overall row.
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(d1 = list(kind = "depth", parent = "overall", order = 1,
                      counts = c(a = 5, b = 3, c = 2))))
  expect_error(
    neoipcr:::decide_ssi_disclosure(rows),
    "depth `d1` has 5 procedures for department `a`, but the overall row has 24",
    class = "neoipcr_ssi_min_partition")
})

test_that("the decision refuses a depth whose counts before the exclusions differ from the overall row's", {
  # The depth's counts equal the overall row's after the exclusions, but its
  # before-exclusion counts differ in one department, so only the before-side
  # equality check refuses it. §13.10.2 holds a depth to the overall row's
  # procedures on both sides, not the remaining ones alone.
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(d1 = list(kind = "depth", parent = "overall", order = 1,
                      counts = c(a = 24, b = 12, c = 12, d = 8),
                      before = c(a = 30, b = 12, c = 12, d = 8))))
  expect_error(
    neoipcr:::decide_ssi_disclosure(rows),
    "depth `d1` has 30 procedures before the exclusions for department `a`, but the overall row has 24",
    class = "neoipcr_ssi_min_partition")
})

test_that("a remainder under a pooled group gets pooled status", {
  s1 <- list(kind = "stratum", parent = "g1", order = 1,
             counts = c(a = 4, b = 2, c = 2, d = 1))
  rem <- list(kind = "remainder", parent = "g1", order = 9,
              counts = c(a = 2, b = 1, c = 1, d = 1))
  g1 <- list(kind = "group", parent = "overall", order = 1,
             counts = .ssi_sum_counts(list(s1$counts, rem$counts)))
  g2 <- list(kind = "group", parent = "overall", order = 2,
             counts = c(a = 2, b = 4, c = 4, d = 2))
  g3 <- list(kind = "group", parent = "overall", order = 3,
             counts = c(a = 12, b = 5, c = 5, d = 4))
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = .ssi_sum_counts(
                             list(g1$counts, g2$counts, g3$counts)))),
    do.call(rows_of, list(g1 = g1, s1 = s1, rem = rem, g2 = g2, g3 = g3)))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "rem"], "pooled")
  expect_false(out$shows_footnote[out$row == "rem"])
})

test_that("ssi_cell_class counts a cell whose procedures all left below the minimum, not empty", {
  # Procedures before the exclusions and none left: below, so it is protected.
  expect_equal(neoipcr:::ssi_cell_class(c(a = 0, b = 0), before = 8), "below")
  # None before the exclusions at all: empty, needing no protection.
  expect_equal(neoipcr:::ssi_cell_class(c(a = 0, b = 0), before = 0), "empty")
  expect_equal(neoipcr:::ssi_cell_class(numeric(0), before = 0), "empty")
})

test_that("the cascade withholds a printed stratum beneath a group it withholds", {
  # g2 is open, so its stratum s1 prints; the cascade then withholds g2 to close
  # the overall row over g1, and s1 states g2's procedures outright, so s1 goes.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 13, b = 7, c = 6, d = 2))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 5, b = 3, c = 3)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 8, b = 4, c = 3, d = 2)),
      s1 = list(kind = "stratum", parent = "g2", order = 1,
                counts = c(a = 8, b = 4, c = 3, d = 2))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_setequal(out$row[out$status == "withheld"], c("g1", "g2", "s1"))
  expect_equal(out$status[out$row == "overall"], "printed")
})

test_that("the decision refuses a row with no department, naming the cell", {
  rows <- rbind(
    rows_of(overall = open_overall),
    data.frame(row = "g1", kind = "group", parent = "overall", order = 1,
               department = NA_character_, procedures = 5,
               procedures_before_exclusions = 5, stringsAsFactors = FALSE))
  expect_error(neoipcr:::decide_ssi_disclosure(rows), "g1",
               class = "neoipcr_ssi_min_rows")
})

test_that("the decision refuses two rows for one cell and department, naming the cell", {
  rows <- data.frame(
    row = "overall", kind = "overall", parent = NA_character_, order = 0,
    department = c("a", "b", "a"), procedures = c(10, 10, 6),
    procedures_before_exclusions = c(10, 10, 6), stringsAsFactors = FALSE)
  expect_error(neoipcr:::decide_ssi_disclosure(rows), "overall",
               class = "neoipcr_ssi_min_rows")
})

test_that("a cascade-withheld group hides only the fewest child, not every one", {
  # g2 is withheld to close the overall row over g1. Its two open strata sum to
  # it, so one must go — the fewest (s2) — but hiding both would give up an open
  # cell no total can recover a suppressed one from.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 20, b = 11, c = 10, d = 7))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 5, b = 4, c = 3, d = 2)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 15, b = 7, c = 7, d = 5)),
      s1 = list(kind = "stratum", parent = "g2", order = 1,
                counts = c(a = 8, b = 4, c = 4, d = 2)),
      s2 = list(kind = "stratum", parent = "g2", order = 2,
                counts = c(a = 7, b = 3, c = 3, d = 3))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_setequal(out$row[out$status == "withheld"], c("g1", "g2", "s2"))
  expect_equal(out$status[out$row == "s1"], "printed")
  expect_equal(out$status[out$row == "overall"], "printed")
})

test_that("ssi_withheld_roots keeps only withheld cells with no withheld ancestor", {
  parent <- c(overall = NA_character_, g2 = "overall", s1 = "g2", s2 = "g2")
  # s1 and s2 share the withheld ancestor g2, so only g2's procedures are summed.
  expect_setequal(
    neoipcr:::ssi_withheld_roots(c("g2", "s1", "s2"), parent), "g2")
  # With g2 not withheld, the two strata are their own roots.
  expect_setequal(
    neoipcr:::ssi_withheld_roots(c("s1", "s2"), parent), c("s1", "s2"))
})

test_that("a printed stratum a zero department row cannot hide behind still states its group", {
  # The cascade-descends fixture, but s1 lists a department at zero that g2
  # omits. Laying the two over their departments and reading the missing one as
  # zero shows s1 holds g2, so s1 goes with it; comparing department names would
  # call them unlike and leave s1 printed, giving g2's total back.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 13, b = 7, c = 6, d = 2))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 5, b = 3, c = 3)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 8, b = 4, c = 3, d = 2)),
      s1 = list(kind = "stratum", parent = "g2", order = 1,
                counts = c(a = 8, b = 4, c = 3, d = 2, e = 0))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_setequal(out$row[out$status == "withheld"], c("g1", "g2", "s1"))
})

test_that("summing a withheld stratum with its group would falsely meet the minimum", {
  # g2 alone is below the minimum; g2 summed with its own withheld stratum s1
  # clears it. The roots sum g2, keeping the cascade going to a further cell; the
  # naive sum would declare the withheld set open and stop the cascade early.
  parent <- c(overall = NA_character_, g2 = "overall", s1 = "g2")
  counts <- list(g2 = c(a = 11, b = 10, c = 1), s1 = c(c = 1))
  roots <- neoipcr:::ssi_withheld_roots(c("g2", "s1"), parent)
  roots_union <- neoipcr:::ssi_union_of_counts(
    lapply(roots, function(r) counts[[r]]))
  naive_union <- neoipcr:::ssi_union_of_counts(
    lapply(c("g2", "s1"), function(r) counts[[r]]))
  expect_equal(neoipcr:::ssi_cell_class(roots_union), "below")
  expect_equal(neoipcr:::ssi_cell_class(naive_union), "open")
})

test_that("a group whose strata do not sum to it is refused, after the exclusions", {
  # g1 holds 16 of department a but its one stratum holds 10; the groups still
  # sum to the overall row, so the mismatch is g1's own children.
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 16, b = 6, c = 6, d = 4))),
    rows_of(s1 = list(kind = "stratum", parent = "g1", order = 1,
                      counts = c(a = 10, b = 6, c = 6, d = 4))),
    rows_of(g2 = list(kind = "group", parent = "overall", order = 2,
                      counts = c(a = 8, b = 6, c = 6, d = 4))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "g1.*procedures for department",
               class = "neoipcr_ssi_min_partition")
})

test_that("a group whose strata do not sum before the exclusions is refused", {
  # The strata add up to g1 after the exclusions, but before them s1 holds 22 of
  # department a where g1 holds 16, so only the before column fails to partition.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 24, b = 12, c = 12, d = 8),
                           before = c(a = 24, b = 12, c = 12, d = 8))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 16, b = 6, c = 6, d = 4),
                before = c(a = 16, b = 6, c = 6, d = 4)),
      s1 = list(kind = "stratum", parent = "g1", order = 1,
                counts = c(a = 16, b = 6, c = 6, d = 4),
                before = c(a = 22, b = 6, c = 6, d = 4))),
    rows_of(g2 = list(kind = "group", parent = "overall", order = 2,
                      counts = c(a = 8, b = 6, c = 6, d = 4),
                      before = c(a = 8, b = 6, c = 6, d = 4))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "g1.*procedures before the exclusions for department",
               class = "neoipcr_ssi_min_partition")
})

test_that("groups that do not sum to the overall row are refused, after the exclusions", {
  # Both groups are childless, so only the overall-to-groups sum can fail.
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 10, b = 5, c = 5, d = 3)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 8, b = 6, c = 6, d = 4))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "overall.*procedures for department",
               class = "neoipcr_ssi_min_partition")
})

test_that("groups that sum after but not before the exclusions are refused", {
  # The groups reach the overall row's procedures but not its 30 of department a
  # before the exclusions, so the before column is what fails.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 24, b = 12, c = 12, d = 8),
                           before = c(a = 30, b = 12, c = 12, d = 8))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 16, b = 6, c = 6, d = 4),
                before = c(a = 16, b = 6, c = 6, d = 4)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 8, b = 6, c = 6, d = 4),
                before = c(a = 8, b = 6, c = 6, d = 4))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "overall.*procedures before the exclusions for department",
               class = "neoipcr_ssi_min_partition")
})

test_that("a group with no stratum or remainder rows passes the partition check", {
  # A group not broken into strata stands as one remainder; the cascade never
  # descends into a cell without children, so it is not refused for lacking them.
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 24, b = 12, c = 12, d = 8))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "overall"], "printed")
  expect_equal(out$status[out$row == "g1"], "printed")
})

test_that("a row whose kind is not one the decision handles is refused", {
  # An unrecognized kind is governed by none of the rules and would print by
  # default; this pins that such a row is refused rather than printed open.
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(x = list(kind = "widget", parent = "overall", order = 1,
                     counts = c(a = 5, b = 3, c = 3))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "kind the decision does not handle",
               class = "neoipcr_ssi_min_rows")
})

test_that("the p% rule reads the departments beyond the two largest together, not each", {
  # The rule (API-DESIGN §13.10.4) tests what the departments beyond the two
  # largest TOGETHER contribute against 10% of the largest. Here c, d, e and f
  # together hold 4, twice the 2 that is 10% of the largest (20), which publishes
  # the cell, while each of them alone (1, which is 5% of 20) falls short of that
  # 10% and would withhold it under a per-department reading §13.10.4 does not give.
  expect_equal(
    neoipcr:::ssi_cell_class(c(a = 20, b = 20, c = 1, d = 1, e = 1, f = 1)),
    "open")
})

test_that("the department test holds its boundaries", {
  # The shared .passes_department_test() (the §13.10.4 department conditions, the
  # cell's own minimum apart). Fewer than three departments never pass.
  expect_false(neoipcr:::.passes_department_test(c(a = 100, b = 100)))
  # The largest department may hold exactly half, but not more.
  expect_true(neoipcr:::.passes_department_test(c(a = 10, b = 6, c = 4)))
  expect_false(neoipcr:::.passes_department_test(c(a = 11, b = 5, c = 4)))
  # The departments beyond the two largest together reach 10% of the largest at
  # the boundary: 10, 10, 1 passes (1 is exactly 10% of 10), 11, 10, 1 fails (1 is
  # under 10% of 11).
  expect_true(neoipcr:::.passes_department_test(c(a = 10, b = 10, c = 1)))
  expect_false(neoipcr:::.passes_department_test(c(a = 11, b = 10, c = 1)))
})

test_that("the decision refuses a cell with more procedures after the exclusions than before", {
  # The exclusions only remove procedures, so a cell cannot hold more after them
  # than before. The two groups partition the overall row on both sides; the
  # inversion in g1 is the sole wrongness, and the refusal names the cell.
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 14, b = 7, c = 7, d = 5),
                before = c(a = 12, b = 6, c = 6, d = 4)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 10, b = 5, c = 5, d = 3),
                before = c(a = 12, b = 6, c = 6, d = 4))))
  expect_error(
    neoipcr:::decide_ssi_disclosure(rows),
    "cell `g1` has more procedures after the exclusions",
    class = "neoipcr_ssi_min_rows")
})

test_that("the decision refuses a non-overall cell with no parent, naming it", {
  # Only the overall row may stand without a parent; a dangling ancestor walk would
  # otherwise read a cell that is not there.
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(g1 = list(kind = "group", order = 1, counts = c(a = 5, b = 3, c = 3))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows), "no parent",
               class = "neoipcr_ssi_min_rows")
})

test_that("the decision refuses a cell naming a parent absent from the table", {
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(g1 = list(kind = "group", parent = "ghost", order = 1,
                      counts = c(a = 5, b = 3, c = 3))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "names a parent that is not in the table",
               class = "neoipcr_ssi_min_rows")
})

test_that("the decision refuses a row with no identifier, naming its position", {
  # The row frame's contract requires a usable identifier; it is refused by
  # position, since a missing one has no name to show. Left in, an NA id is read
  # as the literal name "NA" downstream and the per-cell classification then
  # aborts on it with a misleading count message.
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 24, b = 12, c = 12, d = 8))))
  rows$row[rows$row == "g1"] <- NA_character_
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "position 5 has a missing or empty identifier",
               class = "neoipcr_ssi_min_rows")
})

test_that("the decision refuses a row with an empty identifier, naming its position", {
  # An empty identifier is a usable key in R but not a cell identifier; it is
  # refused the same way an NA one is, rather than silently standing for a cell.
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 24, b = 12, c = 12, d = 8))))
  rows$row[rows$row == "g1"] <- ""
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "position 5 has a missing or empty identifier",
               class = "neoipcr_ssi_min_rows")
})

test_that("the decision names the offending cell for a factor identifier", {
  # A factor identifier is read as character so the identifier guard neither
  # errors nor refuses a valid label, and the count refusal still names the cell.
  rows <- rows_of(overall = list(kind = "overall", order = 0,
                                 counts = c(a = NA, b = 10)))
  rows$row <- factor(rows$row)
  expect_error(neoipcr:::decide_ssi_disclosure(rows), "cell `overall`",
               class = "neoipcr_ssi_min_cell_count")
})

test_that("the decision refuses an empty frame's non-numeric counts cleanly", {
  # A non-numeric count column with no row to name still aborts with the general
  # count refusal, not a subscript error over a row that is not there.
  rows <- data.frame(row = character(0), kind = character(0),
                     parent = character(0), order = integer(0),
                     department = character(0), procedures = character(0),
                     stringsAsFactors = FALSE)
  expect_error(neoipcr:::decide_ssi_disclosure(rows), "count of procedures",
               class = "neoipcr_ssi_min_cell_count")
})

test_that("the decision returns one row per identifier", {
  # A withheld overall row takes the printed rows beneath it through a by-name
  # assignment into the status vector; the result still carries exactly one row
  # for each identifier given, none spurious or appended.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 16, b = 5, c = 5))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 16, b = 5, c = 5)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 0, b = 0, c = 0))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_identical(out$row, unique(rows$row))
})

test_that("an open remainder is withheld alongside a withheld stratum of its group", {
  # The remainder of a group counts among the withheld cells as soon as any
  # stratum of that group is withheld, even when the remainder alone would print.
  # Its footnote (the procedures it stands for) then stays hidden, since a stratum
  # of the group is withheld.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 20, b = 14, c = 14))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 10, b = 7, c = 7)),
      s1 = list(kind = "stratum", parent = "g1", order = 1,
                counts = c(a = 3, b = 2, c = 2)),
      rem = list(kind = "remainder", parent = "g1", order = 9,
                 counts = c(a = 7, b = 5, c = 5)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 10, b = 7, c = 7))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "g1"], "printed")
  expect_equal(out$status[out$row == "s1"], "withheld")
  expect_equal(out$status[out$row == "rem"], "withheld")
  expect_false(out$shows_footnote[out$row == "rem"])
})
