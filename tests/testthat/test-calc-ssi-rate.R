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
  expect_error(neoipcr:::ssi_cell_class(c(8, 4, 4), before = c(1, 2)),
               "single count of procedures",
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

test_that("a withheld overall row withholds the strata and remainder beneath it, not only its groups and depths", {
  # The overall row fails the department test on its own dominant department, so
  # the whole table below it is withheld. An open group g1 sits beneath it, and
  # g1's own rows — an open stratum s1, a below-minimum stratum s2, an open
  # remainder r and an empty stratum e — must all be taken down with it, since a
  # printed one would give the withheld overall row's SSIs back less the rest.
  # Restricting that rule to groups and depths would leave s1 and r printed; the
  # empty stratum stays empty, as §13.10.4 counts no empty cell as suppressed.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 200, b = 20, c = 20))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 40, b = 20, c = 20)),
      s1 = list(kind = "stratum", parent = "g1", order = 1,
                counts = c(a = 12, b = 8, c = 8)),
      s2 = list(kind = "stratum", parent = "g1", order = 2,
                counts = c(a = 16, b = 4, c = 4)),
      e = list(kind = "stratum", parent = "g1", order = 3,
               counts = c(a = 0, b = 0, c = 0)),
      r = list(kind = "remainder", parent = "g1", order = 9,
               counts = c(a = 12, b = 8, c = 8))),
    rows_of(
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 160, b = 0, c = 0))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "overall"], "withheld")
  expect_setequal(
    out$row[out$status == "withheld"], c("overall", "g1", "g2", "s1", "s2", "r"))
  expect_equal(out$status[out$row == "e"], "empty")
})

test_that("the cascade tests each total on its own, so a printed group cannot shield an exposed one", {
  # g1 is below the minimum; the pool would hold every group and so forms none,
  # leaving g2 printed. g2's own stratum and remainder are below and withheld,
  # and together they meet the minimum — but they meet it as g2's total, not as a
  # shield for g1, whose exposure runs along the overall row to g2's printed cell.
  # A union taken over the withheld cells of unrelated totals lets one total's
  # withheld cells hide another total's exposure, so each total is tested against
  # its own withheld cells, counted by what each cell still hides. g1's exposure
  # then runs along the overall row to g2's printed cell, and the cascade
  # withholds g2, the printed group that would give g1 back.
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

test_that("the cascade leaves a printed stratum when the family's hidden set already meets the minimum", {
  # Three groups below the minimum leave a pool that holds them all, so no pooled
  # row forms and the overall row prints on its own cell. The third group carries an
  # open stratum p, printed under the withheld group because it alone does not sum
  # to it. p is the leaked cell of the overall family, and the family's hidden set
  # — g1, g2 and the residue of g3 that p does not show, (16, 6, 6, 24) — is already
  # open, so the open-set guard lets p print. Removing that guard withholds p here.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 22, b = 11, c = 11, d = 24))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 5, b = 3, c = 3)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 5, b = 3, c = 3))))
  g3 <- rbind(
    rows_of(g3 = list(kind = "group", parent = "overall", order = 3,
                      counts = c(a = 12, b = 5, c = 5, d = 24))),
    rows_of(
      p = list(kind = "stratum", parent = "g3", order = 1,
               counts = c(a = 6, b = 5, c = 5)),
      q = list(kind = "stratum", parent = "g3", order = 2,
               counts = c(a = 6, d = 24))))
  rows <- rbind(rows, g3)
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "overall"], "printed")
  expect_equal(out$status[out$row == "p"], "printed")
  withheld <- out$row[out$status == "withheld"]
  expect_setequal(withheld, c("g1", "g2", "g3", "q"))
  expect_false(any(out$is_pool))
})

test_that("the cascade's choice among cells of two groups does not depend on row order", {
  # g0 below the minimum; gA (order 2) and gB (order 3) open, each split into three
  # open strata of (4, 4, 4, 4); the overall row is their sum and prints on its own
  # cell. The overall family's hidden set is g0's (40, 1, 1), below, so the cascade
  # closes it by withholding the printed cells beneath it. The strata of the two groups
  # tie in total, order number and kind, so the owning group's order decides: gA's three
  # strata go before gB's, and gB's last stratum b3 is left printed. gA's strata are
  # named x1, x2, x3 so they sort after gB's b1, b2, b3, which pins the owning group's
  # order number as what the cascade follows rather than the identifier's sort order; and
  # the same table reaches that one decision whichever group's rows come first in the
  # frame.
  build <- function(gA_first) {
    ov <- rows_of(overall = list(kind = "overall", order = 0,
                                 counts = c(a = 64, b = 25, c = 25, d = 24)))
    g0 <- rows_of(g0 = list(kind = "group", parent = "overall", order = 1,
                            counts = c(a = 40, b = 1, c = 1)))
    stratum <- function(parent, order) {
      list(kind = "stratum", parent = parent, order = order,
           counts = c(a = 4, b = 4, c = 4, d = 4))
    }
    ga <- rows_of(
      gA = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 12, b = 12, c = 12, d = 12)),
      x1 = stratum("gA", 1), x2 = stratum("gA", 2), x3 = stratum("gA", 3))
    gb <- rows_of(
      gB = list(kind = "group", parent = "overall", order = 3,
                counts = c(a = 12, b = 12, c = 12, d = 12)),
      b1 = stratum("gB", 1), b2 = stratum("gB", 2), b3 = stratum("gB", 3))
    if (gA_first) rbind(ov, g0, ga, gb) else rbind(ov, g0, gb, ga)
  }
  for (gA_first in c(TRUE, FALSE)) {
    out <- neoipcr:::decide_ssi_disclosure(build(gA_first))
    withheld <- out$row[out$status == "withheld"]
    # The discriminator: the lower-key group's strata (gA, order 2) go first, so x1 is
    # withheld and the higher-key group's last stratum b3 is the one left printed.
    expect_equal(out$status[out$row == "x1"], "withheld")
    expect_equal(out$status[out$row == "b3"], "printed")
    expect_setequal(withheld, c("g0", "gA", "gB", "x1", "x2", "x3", "b1", "b2"))
    expect_equal(out$status[out$row == "overall"], "printed")
  }
})

test_that("the remainder is withheld under a group withheld from the start, so its stratum that meets the minimum prints", {
  # g0 below; G below from the start, department d holding more than half its
  # procedures; stratum h below, stratum s open, remainder r open. A stratum (h) is
  # withheld, so the remainder counts among the withheld cells whether or not the
  # group prints (§13.10.4). With r withheld, the overall family's hidden set — g0
  # plus G less the s it still shows, (16, 16, 6, 35) — meets the minimum, so the
  # cascade leaves s printed; a hidden_contribution counts only what a withheld cell
  # still shows, so leaving r printed would understate the set and wrongly withhold s.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 22, b = 21, c = 11, d = 35))),
    rows_of(g0 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 10, b = 10))),
    rows_of(G = list(kind = "group", parent = "overall", order = 2,
                     counts = c(a = 12, b = 11, c = 11, d = 35))),
    rows_of(
      h = list(kind = "stratum", parent = "G", order = 1, counts = c(d = 35)),
      s = list(kind = "stratum", parent = "G", order = 2,
               counts = c(a = 6, b = 5, c = 5)),
      r = list(kind = "remainder", parent = "G", order = 3,
               counts = c(a = 6, b = 6, c = 6))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "overall"], "printed")
  expect_equal(out$status[out$row == "s"], "printed")
  expect_equal(out$status[out$row == "r"], "withheld")
  # §13.10.4 withholds the remainder's footnote with the remainder itself.
  expect_false(out$shows_footnote[out$row == "r"])
  withheld <- out$row[out$status == "withheld"]
  expect_setequal(withheld, c("g0", "G", "h", "r"))
  expect_false(any(out$is_pool))
})

test_that("the cascade releases a printed group's stratum and keeps its remainder withheld when it withholds the group", {
  # The other path to the same outcome: G open from the start, stratum h below, s and
  # r open. G's strata step withholds the below stratum h and joins the open stratum s to
  # close G's total; the cascade then withholds G and releases s to print. r stays
  # withheld because a group's remainder is withheld while any stratum of it is withheld:
  # the strata step sets it here, and the cascade would hold it withheld in any case, as
  # its release reaches only the strata the step joined and never a remainder. A group
  # withheld from the start and one the cascade withholds thus agree on the remainder, as
  # §13.10.4 requires.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 22, b = 21, c = 11, d = 30))),
    rows_of(g0 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 10, b = 10))),
    rows_of(G = list(kind = "group", parent = "overall", order = 2,
                     counts = c(a = 12, b = 11, c = 11, d = 30))),
    rows_of(
      h = list(kind = "stratum", parent = "G", order = 1, counts = c(d = 30)),
      s = list(kind = "stratum", parent = "G", order = 2,
               counts = c(a = 6, b = 5, c = 5)),
      r = list(kind = "remainder", parent = "G", order = 3,
               counts = c(a = 6, b = 6, c = 6))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "overall"], "printed")
  expect_equal(out$status[out$row == "s"], "printed")
  expect_equal(out$status[out$row == "r"], "withheld")
  withheld <- out$row[out$status == "withheld"]
  expect_setequal(withheld, c("g0", "G", "h", "r"))
  expect_false(any(out$is_pool))
})

test_that("a cascade-withheld group loses its remainder to the descent and one stratum to the family set", {
  # g0 below; G open from the start with strata s1, s2, s3 and remainder r, all open. The
  # cascade withholds G. Its descent then takes the remainder r: with r printed, each stratum
  # ranks at its own 16 plus r's 16 while r alone is 16, so r is the fewest child to withhold
  # (§13.10.4). With r gone the overall family's hidden set is g0 plus G less its printed
  # strata, (6, 6, 4, 20), still below, so the family set withholds a stratum to lift it to
  # the minimum. Each of s1, s2 and s3 meets it and all three total 16, so the stratum
  # number decides and s1 falls, leaving s2 and s3 printed. Neither the descent nor the
  # family set left a printed remainder behind a withheld stratum, so the cascade's first
  # step never fires here; that step is the net for a group withheld from the start.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 22, b = 21, c = 17, d = 24))),
    rows_of(g0 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(d = 20))),
    rows_of(G = list(kind = "group", parent = "overall", order = 2,
                     counts = c(a = 22, b = 21, c = 17, d = 4))),
    rows_of(
      s1 = list(kind = "stratum", parent = "G", order = 1, counts = c(a = 6, b = 6, c = 4)),
      s2 = list(kind = "stratum", parent = "G", order = 2,
                counts = c(a = 4, b = 4, c = 4, d = 4)),
      s3 = list(kind = "stratum", parent = "G", order = 3, counts = c(a = 6, b = 5, c = 5)),
      r = list(kind = "remainder", parent = "G", order = 4, counts = c(a = 6, b = 6, c = 4))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "overall"], "printed")
  expect_equal(out$status[out$row == "G"], "withheld")
  expect_equal(out$status[out$row == "s1"], "withheld")
  expect_equal(out$status[out$row == "s2"], "printed")
  expect_equal(out$status[out$row == "r"], "withheld")
  # §13.10.4 withholds the remainder's footnote with the remainder itself.
  expect_false(out$shows_footnote[out$row == "r"])
  withheld <- out$row[out$status == "withheld"]
  expect_setequal(withheld, c("g0", "G", "s1", "r"))
  expect_false(any(out$is_pool))
})

test_that("the descent withholds a withheld group's remainder, not a stratum that would drag it along", {
  # g0 below; G open from the start with strata s1 and s2 and remainder r, all open, and
  # the remainder the largest child by its own total. The cascade withholds G. The descent
  # must then withhold the fewest child that stops the printed children stating G, counting
  # each stratum together with the printed remainder it brings along: s1 costs its own 16
  # plus r's 36, s2 its 30 plus r's 36, while r withheld alone costs only 36. So the descent
  # takes r, whose loss alone already breaks the children's sum, and g0 plus r,
  # (12, 12, 12, 20), meets the minimum — no stratum need fall (§13.10.4 counts each
  # stratum with the printed remainder it drags).
  # Ranking strata by their own totals would take s1 (16) instead and withhold r beside it: an
  # extra withheld stratum nothing requires, since the table with s1 printed passes.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 26, b = 26, c = 26, d = 24))),
    rows_of(g0 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(d = 20))),
    rows_of(G = list(kind = "group", parent = "overall", order = 2,
                     counts = c(a = 26, b = 26, c = 26, d = 4))),
    rows_of(
      s1 = list(kind = "stratum", parent = "G", order = 1,
                counts = c(a = 4, b = 4, c = 4, d = 4)),
      s2 = list(kind = "stratum", parent = "G", order = 2,
                counts = c(a = 10, b = 10, c = 10)),
      r = list(kind = "remainder", parent = "G", order = 3,
               counts = c(a = 12, b = 12, c = 12))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "overall"], "printed")
  expect_equal(out$status[out$row == "G"], "withheld")
  expect_equal(out$status[out$row == "s1"], "printed")
  expect_equal(out$status[out$row == "s2"], "printed")
  expect_equal(out$status[out$row == "r"], "withheld")
  # §13.10.4 withholds the remainder's footnote with the remainder itself.
  expect_false(out$shows_footnote[out$row == "r"])
  withheld <- out$row[out$status == "withheld"]
  expect_setequal(withheld, c("g0", "G", "r"))
  expect_false(any(out$is_pool))
})

test_that("the cascade releases a stratum its group's strata step withheld once the group is withheld", {
  # g0 below; g2 open, its strata h below, s1 and s2 open. While g2 prints, the strata
  # step withholds s1 beside h to close g2's total. The cascade then withholds g2 itself:
  # with g2 gone the strata step's reason disappears, and s1 is left to print, since the
  # residue of the family the cascade now hides — g0 plus the h that still stands,
  # (8, 7, 7) — meets the minimum on its own. §13.10.4 leaves a withheld group's strata
  # to print in their own right once the group's total no longer prints.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 26, b = 21, c = 21))),
    rows_of(g0 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 5, b = 4, c = 4))),
    rows_of(
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 21, b = 17, c = 17)),
      h = list(kind = "stratum", parent = "g2", order = 1,
               counts = c(a = 3, b = 3, c = 3)),
      s1 = list(kind = "stratum", parent = "g2", order = 2,
                counts = c(a = 8, b = 6, c = 6)),
      s2 = list(kind = "stratum", parent = "g2", order = 3,
                counts = c(a = 10, b = 8, c = 8))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "overall"], "printed")
  expect_equal(out$status[out$row == "s1"], "printed")
  expect_equal(out$status[out$row == "s2"], "printed")
  withheld <- out$row[out$status == "withheld"]
  expect_setequal(withheld, c("g0", "g2", "h"))
})

test_that("a stratum open beneath a group withheld from the start prints without any release", {
  # The other path: g2 is below the minimum from the start (its department d holds
  # more than half its procedures), so it never reaches the strata step. Its open
  # stratum s1 prints because it alone does not sum to the withheld group, and its
  # below-minimum stratum s2 is withheld at the cell class. No release is involved,
  # and the family the cascade hides — g0 plus the residue of g2 that s1 does not
  # show, (11, 4, 4, 18) — already meets the minimum, so the cascade leaves s1 to
  # print. The cascade's release must not change this path.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 17, b = 9, c = 9, d = 18))),
    rows_of(g0 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 11, b = 4, c = 4))),
    rows_of(
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 6, b = 5, c = 5, d = 18)),
      s1 = list(kind = "stratum", parent = "g2", order = 1,
                counts = c(a = 6, b = 5, c = 5)),
      s2 = list(kind = "stratum", parent = "g2", order = 2,
                counts = c(d = 18))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "overall"], "printed")
  expect_equal(out$status[out$row == "s1"], "printed")
  withheld <- out$row[out$status == "withheld"]
  expect_setequal(withheld, c("g0", "g2", "s2"))
})

test_that("the cascade withholds another group's leaked stratum in the pass after a release", {
  # g0 (one department) and g1 (a department holding more than half) are below the
  # minimum from the start, so neither reaches the strata step and g1's open stratum
  # p prints beneath the withheld group. G is open, its stratum h below and its open
  # stratum s joined to close G's total: while G prints, h plus s is open, so G's own
  # family asks for nothing. The first pass finds the overall family's hidden set —
  # g0 plus the residue of g1 that p does not show — below the minimum, and withholds
  # G, the only leaked cell that lifts that set to the minimum; the release returns s
  # to the printed side. The pass after reads the table with s printed: G now hides
  # only h, the overall hidden set is still below the minimum, and both p and the
  # released s leak it and would meet the minimum together — the smaller one, p,
  # falls, and s is left to print. With p gone g1 hides its whole count, the overall
  # hidden set meets the minimum, and the cascade stops (§13.10.4). Without the
  # release, G's whole count hides behind its withheld strata, the overall hidden set
  # already meets the minimum, and p is left printed.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 25, b = 18, c = 18, d = 25))),
    rows_of(g0 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(d = 25))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 11, b = 5, c = 5)),
      p = list(kind = "stratum", parent = "g1", order = 1,
               counts = c(a = 6, b = 5, c = 5)),
      q = list(kind = "stratum", parent = "g1", order = 2, counts = c(a = 5))),
    rows_of(
      G = list(kind = "group", parent = "overall", order = 3,
               counts = c(a = 14, b = 13, c = 13)),
      h = list(kind = "stratum", parent = "G", order = 1, counts = c(a = 5, b = 5, c = 5)),
      s = list(kind = "stratum", parent = "G", order = 2,
               counts = c(a = 9, b = 8, c = 8))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "overall"], "printed")
  expect_equal(out$status[out$row == "s"], "printed")
  expect_equal(out$status[out$row == "p"], "withheld")
  withheld <- out$row[out$status == "withheld"]
  expect_setequal(withheld, c("g0", "g1", "p", "q", "G", "h"))
  expect_false(any(out$is_pool))
})

test_that("the cascade withholds the smaller strata of a group it withholds and prints the largest", {
  # g1 below beside g2, whose three open strata sb, sa and sm all could print. The
  # cascade withholds g2, then descends: the first pass withholds the fewest printed
  # child that still sums to g2, and the family's hidden set then names the next cell
  # to go. The cascade's pick takes the smaller of sb and sa that meets the
  # hidden set; with the pick taking the largest instead it would withhold sb and
  # leave sa printed, so this fails under that mutation at the decision's output.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 32, b = 20, c = 20, d = 8))),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 7, b = 1, c = 1))),
    rows_of(
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 25, b = 19, c = 19, d = 8)),
      sb = list(kind = "stratum", parent = "g2", order = 1,
                counts = c(a = 9, b = 8, c = 8, d = 4)),
      sa = list(kind = "stratum", parent = "g2", order = 2,
                counts = c(a = 8, b = 7, c = 7, d = 4)),
      sm = list(kind = "stratum", parent = "g2", order = 3,
                counts = c(a = 8, b = 4, c = 4))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "overall"], "printed")
  expect_equal(out$status[out$row == "sb"], "printed")
  withheld <- out$row[out$status == "withheld"]
  expect_setequal(withheld, c("g1", "g2", "sa", "sm"))
})

test_that("the cascade stops when the groups' hidden counts meet the minimum together and no group prints", {
  # All groups are below the minimum. Their pool union equals the overall row and
  # reaches the minimum, but a pool holding every group forms no row. The overall
  # row prints because its own cell is open; its hidden set is open, and no group
  # remains as a leaked cell.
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
  # The refusal reports the count it found, so a reader sees there was none rather
  # than only that the frame was rejected.
  err <- expect_error(neoipcr:::decide_ssi_disclosure(rows), "overall",
                      class = "neoipcr_ssi_min_overall")
  expect_match(conditionMessage(err), "found 0 \\(none\\)")
})

test_that("the decision refuses a row frame with two overall rows, naming them", {
  rows <- rbind(
    rows_of(overall_1 = list(kind = "overall", order = 0,
                              counts = c(a = 8, b = 5, c = 3))),
    rows_of(overall_2 = list(kind = "overall", order = 1,
                              counts = c(a = 8, b = 5, c = 3))))
  # The refusal names the overall rows it found, so the reader sees which two were
  # marked overall rather than only that there are two (a frame with none says "none").
  err <- expect_error(neoipcr:::decide_ssi_disclosure(rows),
                      "exactly one overall row",
                      class = "neoipcr_ssi_min_overall")
  expect_match(conditionMessage(err), "overall_1")
  expect_match(conditionMessage(err), "overall_2")
})

test_that("the decision refuses a row frame without the required columns", {
  rows <- data.frame(row = "overall", kind = "overall",
                     stringsAsFactors = FALSE)
  expect_error(neoipcr:::decide_ssi_disclosure(rows), "columns",
               class = "neoipcr_ssi_min_rows")
})

test_that("the decision refuses two strata of one group sharing an order number, naming them", {
  # A cell's order number is unique among its siblings (§13.9.2 for a group, §13.10.2
  # item 4 for a stratum), so two strata of one group numbered alike make the cascade's
  # choice between them fall to the frame's row
  # order. The children still sum to their group, so this is the only defect, and the
  # refusal names the cells that share the number. A depth row stands before them: the
  # refusal compares only the non-depth siblings, so naming the two strata correctly
  # depends on that subset rather than the full row set being indexed.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 10, b = 10, c = 10, d = 10))),
    rows_of(
      dep = list(kind = "depth", parent = "overall", order = 1,
                 counts = c(a = 10, b = 10, c = 10, d = 10))),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 10, b = 10, c = 10, d = 10))),
    rows_of(
      x = list(kind = "stratum", parent = "g1", order = 1, counts = c(a = 10, b = 10)),
      y = list(kind = "stratum", parent = "g1", order = 1, counts = c(c = 10, d = 10))))
  err <- expect_error(neoipcr:::decide_ssi_disclosure(rows), "share",
                      class = "neoipcr_ssi_min_rows")
  expect_match(conditionMessage(err), "`x`")
  expect_match(conditionMessage(err), "`y`")
  # The refusal omits the depth because it is excluded as a depth, not because its order
  # differs: the depth stands at order 1, the same number g1 and the two strata carry.
  expect_no_match(conditionMessage(err), "dep")
})

test_that("the decision accepts two strata whose order numbers differ only past a formatter's precision", {
  # The uniqueness check compares the order numbers as numbers, so two distinct orders
  # that a decimal formatter would render alike are not read as one. `0.1 + 0.2` is not
  # `0.3` as a double, yet a 15-significant-digit render of both is `0.3`; keying the
  # check on such a render refuses a frame the table can legitimately produce. The
  # children still sum to their group and the overall row is open, so a frame that
  # reaches the cascade shows the two orders were never a collision.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 10, b = 10, c = 10, d = 10))),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 10, b = 10, c = 10, d = 10))),
    rows_of(
      x = list(kind = "stratum", parent = "g1", order = 0.1 + 0.2, counts = c(a = 10, b = 10)),
      y = list(kind = "stratum", parent = "g1", order = 0.3, counts = c(c = 10, d = 10))))
  expect_no_error(out <- neoipcr:::decide_ssi_disclosure(rows))
  expect_equal(out$status[out$row == "overall"], "printed")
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
  # No candidate takes the aggregate to the minimum, so the tie-break on the
  # lower order decides among two equal-smallest candidates.
  agg <- c(a = 2, b = 1, c = 1)
  c1 <- c(a = 2, b = 1, c = 1)
  c2 <- c(a = 2, b = 1, c = 1)
  result <- neoipcr:::ssi_pick_to_meet(
    agg, c("row_c1", "row_c2"), c(2L, 1L), list(c1, c2))
  expect_equal(result, "row_c2")
})

test_that("ssi_pick_to_meet takes the fewest when none meets, below the order tie", {
  # None of the two candidates brings the aggregate to the minimum, so the smaller
  # is taken even though it stands later in the order — the fewest outranks order.
  agg <- c(a = 2, b = 1, c = 1)
  small <- c(a = 2, b = 1, c = 1)   # total 4; later order, but fewest
  large <- c(a = 5, b = 3, c = 3)   # total 11; earlier order, agg + it stays below
  result <- neoipcr:::ssi_pick_to_meet(
    agg, c("row_small", "row_large"), c(2L, 1L), list(small, large))
  expect_equal(result, "row_small")
})

test_that("ssi_pick_to_meet takes the candidate that meets over a smaller one that does not", {
  # The small candidate leaves the aggregate below the minimum while the large one
  # brings it up; the rule prefers the candidate that meets, however few its own
  # procedures, over a smaller one that would leave the set short.
  agg <- c(a = 5, b = 3, c = 3)             # 11, below
  small <- c(a = 1, b = 1, c = 1)           # agg + it = (6,4,4) = 14, still below
  large <- c(a = 12, b = 8, c = 8)          # agg + it = (17,11,11), open
  result <- neoipcr:::ssi_pick_to_meet(
    agg, c("row_small", "row_large"), c(1L, 2L), list(small, large))
  expect_equal(result, "row_large")
})

test_that("ssi_pick_to_meet takes the fewest among several candidates that meet", {
  agg <- c(a = 5, b = 3, c = 3)             # 11, below
  small <- c(a = 12, b = 8, c = 8)          # agg + it opens
  large <- c(a = 20, b = 14, c = 14)        # agg + it opens, with more procedures
  result <- neoipcr:::ssi_pick_to_meet(
    agg, c("row_small", "row_large"), c(1L, 2L), list(small, large))
  expect_equal(result, "row_small")
})

test_that("ssi_pick_to_meet breaks a data-frame tie on a lower column, not position", {
  # The cascade passes a data-frame tie key ordered column by column, so two candidates
  # that tie on the earlier columns fall to a later one rather than to the order they are
  # listed. The frame's checks refuse two siblings with one order number (§13.9.2 for a
  # group, §13.10.2 item 4 for a stratum), so the key's own columns already separate every
  # two cells the cascade chooses among; here two
  # candidates differ only by order number and the lower must win whichever way they are
  # listed.
  agg <- c(a = 2, b = 1, c = 1)
  cand <- c(a = 2, b = 1, c = 1)   # below on its own; the choice falls to the key
  lower <- data.frame(group_rank = 1L, kind = 2L, order = 1)
  higher <- data.frame(group_rank = 1L, kind = 2L, order = 2)
  forward <- neoipcr:::ssi_pick_to_meet(
    agg, c("row_a", "row_b"), rbind(lower, higher), list(cand, cand))
  backward <- neoipcr:::ssi_pick_to_meet(
    agg, c("row_b", "row_a"), rbind(higher, lower), list(cand, cand))
  expect_equal(forward, "row_a")
  expect_equal(backward, "row_a")
})

test_that("ssi_union_of_counts handles fully disjoint department sets", {
  result <- neoipcr:::ssi_union_of_counts(list(
    c(a = 5, b = 3),
    c(c = 7, d = 4)))
  expect_equal(as.integer(result[c("a", "b", "c", "d")]), c(5L, 3L, 7L, 4L))
})

test_that("an empty group is never pooled, even where the pool grows by a fewest pick", {
  # The pool grows through the non-empty groups until it opens, while the empty
  # group e is excluded at every step. §13.10.4 lets an empty cell join no pool.
  # Removing that exclusion makes e pooled, which this test fails on.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 64, b = 62, c = 12))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 40, b = 38)),
      x = list(kind = "group", parent = "overall", order = 2,
               counts = c(a = 7, b = 7, c = 4)),
      y = list(kind = "group", parent = "overall", order = 3,
               counts = c(a = 7, b = 7, c = 4)),
      k = list(kind = "group", parent = "overall", order = 4,
               counts = c(a = 10, b = 10, c = 4)),
      e = list(kind = "group", parent = "overall", order = 5,
               counts = c(a = 0, b = 0, c = 0))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "e"], "empty")
  expect_false(out$is_pool[out$row == "e"])
  expect_setequal(out$row[out$status == "pooled"], c("g1", "x", "y"))
  expect_equal(out$status[out$row == "k"], "printed")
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

test_that("a printed stratum of a cascade-withheld group gives back no withheld set below the minimum", {
  # overall prints; g1 is below and g2 is withheld to close the overall row over
  # it, but g2 still shows its open stratum s1. The overall row less s1 gives back
  # g1 plus the withheld stratum s2 = (15, 5, 5), a set below the minimum with one
  # department above half. The family test counts a withheld group by what it hides
  # (g2 less s1), finds that set below, and withholds the stratum it was showing,
  # so only the overall row prints. §13.10.4 suppresses cells until the suppressed
  # cells meet the minimum together.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 23, b = 12, c = 12, d = 4))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 7, b = 1, c = 1)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 16, b = 11, c = 11, d = 4)),
      s1 = list(kind = "stratum", parent = "g2", order = 1,
                counts = c(a = 8, b = 7, c = 7, d = 4)),
      s2 = list(kind = "stratum", parent = "g2", order = 2,
                counts = c(a = 8, b = 4, c = 4))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_setequal(out$row[out$status == "printed"], "overall")
  expect_setequal(
    out$row[out$status == "withheld"], c("g1", "g2", "s1", "s2"))
})

test_that("a cascade-withheld group's printed stratum and below stratum give back no set below the minimum", {
  # g2 holds an open stratum s1, a below-minimum stratum s2 and
  # a below-minimum remainder r. s2 and r are withheld as below cells; g2 is
  # withheld to close the overall row over g1; counting g2 by what it hides (g2
  # less s1) gives g1 plus s2 plus r = (15, 5, 5), below the minimum, so s1 goes
  # too and only the overall row prints.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 23, b = 12, c = 12, d = 4))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 7, b = 1, c = 1)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 16, b = 11, c = 11, d = 4)),
      s1 = list(kind = "stratum", parent = "g2", order = 1,
                counts = c(a = 8, b = 7, c = 7, d = 4)),
      s2 = list(kind = "stratum", parent = "g2", order = 2,
                counts = c(a = 5, b = 2, c = 2)),
      r = list(kind = "remainder", parent = "g2", order = 9,
               counts = c(a = 3, b = 2, c = 2))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_setequal(out$row[out$status == "printed"], "overall")
  expect_setequal(
    out$row[out$status == "withheld"], c("g1", "g2", "s1", "s2", "r"))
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
  # `.passes_department_test()` checks the §13.10.4 department conditions; the
  # cell's own minimum is tested separately. Fewer than three departments never
  # pass.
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

test_that("the decision refuses an overall row that names a parent", {
  # The overall row is the table's root. If it can name another cell, the cycle
  # checks below the root can stop at it while the children map still closes.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", parent = "g1", order = 0,
                           counts = c(a = 24, b = 12, c = 12, d = 8))),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 24, b = 12, c = 12, d = 8))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "The cell `overall` has a parent; the overall row must stand alone",
               class = "neoipcr_ssi_min_rows")
})

test_that("the decision refuses two remainder cells under one group", {
  # A group's procedures that fall outside its strata are one remainder, not a
  # set of cells the remainder rule has to guess how to combine.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 20, b = 14, c = 14))),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 20, b = 14, c = 14))),
    rows_of(s1 = list(kind = "stratum", parent = "g1", order = 1,
                      counts = c(a = 10, b = 7, c = 7))),
    rows_of(r1 = list(kind = "remainder", parent = "g1", order = 999,
                      counts = c(a = 5, b = 4, c = 3))),
    rows_of(r2 = list(kind = "remainder", parent = "g1", order = 998,
                      counts = c(a = 5, b = 3, c = 4))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "The cell `g1` has 2 remainder cells",
               class = "neoipcr_ssi_min_rows")
})

test_that("the decision refuses a parent cycle among cells that are present", {
  # Missing and dangling parents are refused, but two existing cells can still
  # name each other as ancestors. Without a refusal, the cascade's descent can
  # revisit the same child forever rather than decide.
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(
      g1 = list(kind = "group", parent = "g2", order = 1,
                counts = c(a = 8, b = 4, c = 4)),
      g2 = list(kind = "group", parent = "g1", order = 2,
                counts = c(a = 16, b = 8, c = 8))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows), "parent cycle",
               class = "neoipcr_ssi_min_rows")
})

test_that("the decision refuses children beneath a stratum", {
  # The disclosure rules treat strata and remainders as leaves. A printed child
  # beneath one would make the cascade's printed-descendant walk subtract counts
  # the table's partition does not account for.
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 16, b = 8, c = 8))),
    rows_of(s1 = list(kind = "stratum", parent = "g1", order = 1,
                      counts = c(a = 8, b = 4, c = 4))),
    rows_of(s2 = list(kind = "stratum", parent = "s1", order = 1,
                      counts = c(a = 4, b = 2, c = 2))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "cannot stand beneath the stratum row",
               class = "neoipcr_ssi_min_rows")
})

test_that("the decision refuses a stratum directly beneath the overall row", {
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(s1 = list(kind = "stratum", parent = "overall", order = 1,
                      counts = c(a = 16, b = 8, c = 8))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "cannot stand beneath the overall row",
               class = "neoipcr_ssi_min_rows")
})

test_that("the decision refuses a depth beneath a group", {
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 16, b = 8, c = 8))),
    rows_of(d1 = list(kind = "depth", parent = "g1", order = 1,
                      counts = c(a = 8, b = 4, c = 4))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "cannot stand beneath the group row",
               class = "neoipcr_ssi_min_rows")
})

test_that("the decision refuses children beneath a remainder", {
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(g1 = list(kind = "group", parent = "overall", order = 1,
                      counts = c(a = 16, b = 8, c = 8))),
    rows_of(rem = list(kind = "remainder", parent = "g1", order = 999,
                       counts = c(a = 16, b = 8, c = 8))),
    rows_of(s1 = list(kind = "stratum", parent = "rem", order = 1,
                      counts = c(a = 8, b = 4, c = 4))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "cannot stand beneath the remainder row",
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

test_that("the decision refuses one identifier standing for two cells", {
  # Distinct table cells must have distinct ids. Left unrefused, `unique(rows$row)`
  # collapses them into one cell and later rules read one cell's kind, counts, or
  # parent as another's.
  overall_row <- rows_of(overall = list(kind = "overall", order = 0,
                                         counts = c(a = 8)))
  group_row <- rows_of(overall = list(kind = "group", parent = "overall",
                                       order = 1, counts = c(b = 5)))
  rows <- rbind(overall_row, group_row)
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "The identifier `overall` is used by more than one cell",
               class = "neoipcr_ssi_min_rows")
})

test_that("the decision names a cell when several pairs share identifiers", {
  # The refusal names one offending cell regardless of how many identifiers are
  # duplicated; selecting all of them would turn the disclosure refusal into an
  # unclassed subscript error.
  overall1 <- rows_of(dup = list(kind = "overall", order = 0,
                                  counts = c(a = 8)))
  overall2 <- rows_of(dup = list(kind = "depth", parent = "overall",
                                  order = 1, counts = c(b = 8)))
  group1 <- rows_of(dup2 = list(kind = "group", parent = "overall",
                                  order = 1, counts = c(c = 5)))
  group2 <- rows_of(dup2 = list(kind = "stratum", parent = "dup2",
                                  order = 1, counts = c(d = 5)))
  rows <- rbind(overall1, overall2, group1, group2)
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "The identifier `dup` is used by more than one cell",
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

test_that("a well-formed table with factor columns decides as its character form does", {
  # The row frame may carry its cell, kind, parent, department, and order columns
  # as factors. Each must be read by its label, and a numeric order column must be
  # read as that number rather than a factor.
  oc <- c(a = 24, b = 12, c = 12, d = 8)
  char_rows <- rbind(
    rows_of(d1 = list(kind = "depth", parent = "overall", order = 1,
                      counts = oc)),
    rows_of(overall = list(kind = "overall", order = 0, counts = oc)))
  factor_rows <- char_rows
  factor_rows$row <- factor(char_rows$row)
  factor_rows$parent <- factor(char_rows$parent)
  factor_rows$kind <- factor(char_rows$kind)
  factor_rows$department <- factor(char_rows$department)
  factor_rows$order <- factor(char_rows$order)
  out <- neoipcr:::decide_ssi_disclosure(factor_rows)
  expect_identical(out, neoipcr:::decide_ssi_disclosure(char_rows))
})

test_that("the decision refuses an order that is not a number", {
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(g1 = list(kind = "group", parent = "overall", order = "first",
                      counts = c(a = 24, b = 12, c = 12, d = 8))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "The cell `g1` has an order that is not a finite number",
               class = "neoipcr_ssi_min_rows")
})

test_that("the decision refuses an infinite order", {
  rows <- rbind(
    rows_of(overall = open_overall),
    rows_of(g1 = list(kind = "group", parent = "overall", order = "Inf",
                      counts = c(a = 24, b = 12, c = 12, d = 8))))
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "The cell `g1` has an order that is not a finite number",
               class = "neoipcr_ssi_min_rows")
})

test_that("the decision reports a missing identifier before a bad order", {
  # A missing identifier is refused by position before the order refusal can name
  # a cell by an identifier that is not there.
  rows <- rows_of(bad = list(kind = "overall", order = "first",
                              counts = c(a = 8)))
  rows$row <- NA_character_
  expect_error(neoipcr:::decide_ssi_disclosure(rows),
               "position 1 has a missing or empty identifier",
               class = "neoipcr_ssi_min_rows")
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

test_that("a withheld overall row returns one row per identifier, in input order", {
  # The decision's output contract is one row per input identifier, in the order
  # they first appear. A withheld overall row takes every printed row beneath it
  # into the status vector by name before the result is built; this asserts the
  # output still carries exactly one row per identifier with no duplicate, in the
  # input order — a contract a later change to ssi_result() could break.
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
  expect_identical(anyDuplicated(out$row), 0L)
  expect_identical(out$row, unique(rows$row))
})

test_that("the strata step of a printed group takes the smaller stratum that meets the withheld set", {
  # The printed group contains a below-minimum stratum and two open strata. Either
  # printed stratum closes the withheld set with the withheld one, so the strata step
  # of the printed group takes the smaller, although the larger one stands earlier in
  # the stratum order. This is the strata step, not the cascade; the cascade's own
  # pick over a withheld group's strata is the test that names sb, sa and sm.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 30, b = 24, c = 13))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 30, b = 24, c = 13)),
      h = list(kind = "stratum", parent = "g1", order = 2,
               counts = c(a = 5, b = 1)),
      small = list(kind = "stratum", parent = "g1", order = 3,
                   counts = c(a = 12, b = 11, c = 6)),
      large = list(kind = "stratum", parent = "g1", order = 1,
                   counts = c(a = 13, b = 12, c = 7))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "g1"], "printed")
  expect_equal(out$status[out$row == "h"], "withheld")
  expect_equal(out$status[out$row == "small"], "withheld")
  expect_equal(out$status[out$row == "large"], "printed")
})

test_that("an open remainder is withheld beside an open stratum when another stratum is withheld", {
  # The group has an open stratum and an open remainder beside a below-minimum
  # stratum. The withheld stratum pulls the remainder in even though both other
  # cells could print, while the stratum that helps the withheld set meet the
  # minimum remains open and printed.
  rows <- rbind(
    rows_of(overall = list(kind = "overall", order = 0,
                           counts = c(a = 40, b = 28, c = 28))),
    rows_of(
      g1 = list(kind = "group", parent = "overall", order = 1,
                counts = c(a = 20, b = 14, c = 14)),
      s1 = list(kind = "stratum", parent = "g1", order = 1,
                counts = c(a = 3, b = 2, c = 2)),
      s2 = list(kind = "stratum", parent = "g1", order = 2,
                counts = c(a = 10, b = 7, c = 7)),
      rem = list(kind = "remainder", parent = "g1", order = 9,
                 counts = c(a = 7, b = 5, c = 5)),
      g2 = list(kind = "group", parent = "overall", order = 2,
                counts = c(a = 20, b = 14, c = 14))))
  out <- neoipcr:::decide_ssi_disclosure(rows)
  expect_equal(out$status[out$row == "g1"], "printed")
  expect_equal(out$status[out$row == "s1"], "withheld")
  expect_equal(out$status[out$row == "s2"], "printed")
  expect_equal(out$status[out$row == "rem"], "withheld")
  expect_false(out$shows_footnote[out$row == "rem"])
})

# The department test on records as sets (§13.11.1): records of several stays are
# tested as sets, since one record lying in 3 departments must not open a span on its
# own. A record and its stay department go in as one row per (record, stay department),
# so a record in 3 departments is three rows. The test reads the records as sets: a
# department's part is its distinct records, the total the distinct records, and after
# leaving any one department's records out, the records of at least 2 others must remain.

test_that("the record form never opens a span from one record in several departments", {
  # One record, patient 1, with stays in departments 1, 2, and 3: it is a single
  # record, so removing any one of its departments leaves no record for 2 others.
  expect_false(neoipcr:::.records_span_3_departments(c(1, 1, 1), c(1, 2, 3)))
  expect_false(neoipcr:::.passes_record_department_test(c(1, 1, 1), c(1, 2, 3)))
})

test_that("the record form needs records of 2 other departments, not one shared one", {
  # Patient 1 lies in departments 1 and 2, patient 2 in department 1, patient 3 in
  # department 3. Leaving department 1's records out removes patients 1 and 2, leaving
  # only patient 3 in department 3: the records of one other department, not the two
  # the rule needs, so the span never opens.
  expect_false(neoipcr:::.records_span_3_departments(c(1, 1, 2, 3), c(1, 2, 1, 3)))
  expect_false(neoipcr:::.passes_record_department_test(c(1, 1, 2, 3), c(1, 2, 1, 3)))
})

test_that("the record form counts the total in distinct records, not rows", {
  # Five records, three of them in department 1, with patient 3 carrying a second stay
  # in department 2. Department 1 holds 3 of the 5 distinct records, more than half, so
  # the full test fails on the half clause. The span clause alone still holds: leaving
  # any one department's records out keeps records of 2 others. Reading the records as
  # rows would count patient 3 twice, inflating the total to 6 and making department 1's
  # 3 look like exactly half, which passes the half clause the 5 distinct records fail.
  pk <- c(1, 2, 3, 3, 4, 5)
  dk <- c(1, 1, 1, 2, 2, 3)
  expect_true(neoipcr:::.records_span_3_departments(pk, dk))
  expect_false(neoipcr:::.passes_record_department_test(pk, dk))
})

test_that("the record form picks the two largest departments when records appear out of order", {
  # The two-largest choice must read the parts in the same department order the
  # counts are keyed by. Here the records arrive with department 5 first, so the
  # first-appearance order of departments is 5, 1, 2, 3, 4, while their record parts,
  # in table order, are 1:3, 2:3, 3:1, 4:1, 5:1. Indexing the sorted parts against the
  # appearance order would name {5, 1} as the two largest and reach the 10% clause
  # through the wrong residue. The true two largest are departments 1 and 2, and every
  # record lies in one of them, so the records beyond the two largest is 0 and the test
  # withholds. A build that keyed the parts wrongly returns TRUE here.
  pk <- c("a1", "a1", "a2", "a3", "b1", "b2", "b3", "b1", "a1")
  dk <- c("5", "1", "1", "1", "2", "2", "2", "3", "4")
  expect_true(neoipcr:::.records_span_3_departments(pk, dk))
  expect_false(neoipcr:::.passes_record_department_test(pk, dk))

  # The same with the departments arriving so the leading one is a large part, not a
  # small one: parts 1:3, 2:3, 3:2, 4:1, with department 3 seen first. Indexing the
  # sorted parts against appearance would name {3, 1} and read the residue as 3, a
  # publish; the true two largest are departments 1 and 2 and the residue is 0, so
  # this withholds too.
  pk2 <- c(1, 2, 3, 4, 5, 6, 1, 2, 3)
  dk2 <- c(3, 3, 1, 1, 2, 2, 1, 2, 4)
  expect_false(neoipcr:::.passes_record_department_test(pk2, dk2))
})

test_that("the record form passes on records that genuinely spread over departments", {
  expect_true(neoipcr:::.records_span_3_departments(c(1, 2, 3, 4), c(1, 2, 3, 4)))
  expect_true(neoipcr:::.passes_record_department_test(c(1, 2, 3, 4), c(1, 2, 3, 4)))

  # With one department per record the record form is the counts form: department 1
  # holds records 1 to 5, department 2 records 6 to 8, department 3 records 9 and 10,
  # which is the counts (5, 3, 2) that §13.10.4 opens.
  expect_true(neoipcr:::.passes_record_department_test(
    1:10, c(1, 1, 1, 1, 1, 2, 2, 2, 3, 3)))
  expect_equal(
    neoipcr:::.passes_record_department_test(1:10, c(1, 1, 1, 1, 1, 2, 2, 2, 3, 3)),
    neoipcr:::.passes_department_test(c(5, 3, 2)))
})

test_that("the record form refuses a missing record or stay department", {
  expect_error(
    neoipcr:::.passes_record_department_test(c(1, 2, 3), c(1, NA, 3)),
    class = "neoipcr_department_test_count")
  expect_error(
    neoipcr:::.passes_record_department_test(c(1, NA, 3), c(1, 2, 3)),
    class = "neoipcr_department_test_count")
  expect_error(
    neoipcr:::.records_span_3_departments(c(1, 2, 3), c(1, NA, 3)),
    class = "neoipcr_department_test_count")
})

test_that("the record form treats no records as not passing", {
  expect_false(neoipcr:::.records_span_3_departments(integer(0), integer(0)))
  expect_false(neoipcr:::.passes_record_department_test(integer(0), integer(0)))
})

test_that("the record form refuses a frame whose sides differ in length", {
  # A mismatched join upstream must be refused, not read as a frame of no records:
  # the check runs before the empty decision, so a frame with records on one side
  # only is named even when the record side is the empty one.
  expect_error(
    neoipcr:::.records_span_3_departments(integer(0), c(1, 2, 3)),
    class = "neoipcr_department_test_count")
  expect_error(
    neoipcr:::.passes_record_department_test(integer(0), c(1, 2, 3)),
    class = "neoipcr_department_test_count")
})

test_that("the record form needs 2 distinct records of 2 others to remain", {
  # Patients 1 and 2 each carry stays in two departments: patient 1 in departments
  # 1 and 2, patient 2 in departments 3 and 4. Four departments are spanned and,
  # leaving any one department's records out, a record lies in 2 others — but only
  # one record remains. A record in 2 departments is one patient, so leaving a
  # department out leaves a single patient's record here, not the records of 2
  # others that the rule leaves.
  pk <- c(1, 1, 2, 2)
  dk <- c(1, 2, 3, 4)
  expect_false(neoipcr:::.records_span_3_departments(pk, dk))
  expect_false(neoipcr:::.passes_record_department_test(pk, dk))
})

test_that("the record form decides a tied pair by the smallest residue", {
  # Department 1 holds records 1 and 2, department 2 records 3 and 4, department 3
  # records 1 and 3: all three parts are 2, so all three departments tie for the two
  # largest and the admissible pairs differ. Pair {1, 2} leaves no record outside, pair {1, 3}
  # leaves record 4, pair {2, 3} leaves record 2. A build that reads the pair off
  # the sorted sizes takes whichever the row order happens to place first, so the
  # verdict moves with the row order. The residue is the smallest a pair of the
  # two largest sizes leaves outside, so every row order of one frame decides
  # alike, and this one withholds: some admissible pair leaves no record beyond
  # the two largest.
  base_pk <- c(1, 1, 2, 3, 3, 4)
  base_dk <- c(1, 3, 1, 2, 3, 2)
  orders <- list(
    c(1, 2, 3, 4, 5, 6),
    c(2, 3, 4, 5, 6, 1),
    c(3, 4, 5, 6, 1, 2),
    c(6, 5, 4, 3, 2, 1),
    c(2, 1, 3, 5, 4, 6))
  for (idx in orders) {
    expect_false(neoipcr:::.passes_record_department_test(base_pk[idx], base_dk[idx]))
  }

  # Where every admissible pair leaves its records outside, the verdict is a
  # publish whatever pair the tie admits: department 1 holds records 1 to 3,
  # departments 2 and 3 hold records 4 to 5 and 6 to 7 each, so either of the
  # pairs {1, 2} and {1, 3} leaves the third department's 2 records outside —
  # well clear of the 10% boundary, 0.3, set by the largest part of 3 — and no row
  # order turns this frame into a withhold.
  pk <- c(1, 2, 3, 4, 5, 6, 7)
  dk <- c(1, 1, 1, 2, 2, 3, 3)
  for (idx in list(1:7, 7:1, c(4, 5, 6, 7, 1, 2, 3))) {
    expect_true(neoipcr:::.passes_record_department_test(pk[idx], dk[idx]))
  }
})

test_that("the record form takes the smallest residue over a tie for the second largest", {
  # Department 1 is the unique largest with records 1 to 11; departments 2 and 3
  # tie for the second largest at 10 records each. Pair {1, 2} leaves record 22
  # outside, one record; pair {1, 3} leaves records 20 and 21, two. The 10%
  # boundary set by the largest part of 11 is two records, so pair {1, 2}
  # withholds and pair {1, 3} publishes: the verdict rides on which tied pair the
  # residue counts, and only the smallest residue decides alike in every row
  # order. A build that resolves just a tie at the top takes the second largest
  # as the row order hands it, and one row order of this frame turns it into a
  # publish.
  pk <- c(1:11, 12:21, 22, 12:19, 1)
  dk <- c(rep(1, 11), rep(2, 10), 3, rep(3, 8), 3)
  expect_false(neoipcr:::.passes_record_department_test(pk, dk))
  n <- length(pk)
  expect_false(neoipcr:::.passes_record_department_test(pk[n:1], dk[n:1]))
})

test_that("the residue ignores a pair of the tied seconds that cannot stand as the 2 largest", {
  # Department 1 is the unique largest with 250 records; departments 2 and 3
  # tie for the second largest at 240 each, holding 130 and 120 of
  # department 1's records plus 110 and 120 of their own; department 4 holds
  # the 20 records none of the others reaches. The pair of the two tied
  # seconds covers every record of department 1 and leaves only department
  # 4's 20 outside, under the 25 that the largest part sets as the 10%
  # boundary — but it cannot stand as the 2 largest. The pairs that can leave
  # 140 and 130 outside, both over the boundary, so the frame publishes: a
  # build that minimized over every pair of the tied sizes would read the 20
  # and withhold.
  pk <- c(1:250, 1:130, 251:360, 131:250, 361:480, 481:500)
  dk <- c(rep(1, 250), rep(2, 240), rep(3, 240), rep(4, 20))
  expect_true(neoipcr:::.passes_record_department_test(pk, dk))
  n <- length(pk)
  expect_true(neoipcr:::.passes_record_department_test(pk[n:1], dk[n:1]))
})

test_that("the record form counts a department's part by its distinct records", {
  # Record 1 stands in two rows of department 1, records 2 and 3 once each in
  # departments 2 and 3: the parts are one record apiece and the frame opens.
  # Counting rows would make department 1's part 2 records of the 3 distinct —
  # more than half — and this same frame would withhold.
  expect_true(neoipcr:::.passes_record_department_test(c(1, 1, 2, 3), c(1, 1, 2, 3)))
})

# The counts form refuses a count it cannot read (§13.10.4), so a malformed tally is
# named rather than turned into a bare NA where a logical is expected. It runs in
# doubles, so it has no integer range to refuse: a large count simply decides.

test_that("the counts form refuses a count vector it cannot read", {
  expect_error(neoipcr:::.passes_department_test(c(10, 10, NA)),
               class = "neoipcr_department_test_count")
  expect_error(neoipcr:::.passes_department_test(c(10, 10, -1)),
               class = "neoipcr_department_test_count")
  expect_error(neoipcr:::.passes_department_test(c(10, 10, 1.5)),
               class = "neoipcr_department_test_count")
  # A logical is neither a count of 1 nor a count of 0; an infinite or
  # character-valued tally names a broken upstream.
  expect_error(neoipcr:::.passes_department_test(c(TRUE, TRUE, TRUE)),
               class = "neoipcr_department_test_count")
  expect_error(neoipcr:::.passes_department_test(c(10, 10, Inf)),
               class = "neoipcr_department_test_count")
  expect_error(neoipcr:::.passes_department_test(c("10", "10", "10")),
               class = "neoipcr_department_test_count")
})

test_that("the counts form decides large counts in double arithmetic", {
  # A whole count within the integer range but above .Machine$integer.max %/% 10 decides
  # like any other whole count: the 10% clause's ×10 of it passes intmax, so integer
  # arithmetic would turn it to NA, while the test's double arithmetic decides exactly —
  # (2.15e8, 2.15e8, 1e7) fails the 10% clause (1e7 is under 10% of 2.15e8), and three
  # equal large counts pass.
  expect_false(neoipcr:::.passes_department_test(c(2.15e8, 2.15e8, 1e7)))
  expect_true(neoipcr:::.passes_department_test(c(2.15e8, 2.15e8, 2.15e8)))
})
