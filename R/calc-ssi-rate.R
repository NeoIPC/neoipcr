# Disclosure control of the SSI rate per 100 procedures: the minimum cell,
# the pooling of the groups below it, and the withholding cascade over the
# table. Pure functions over counts: they take the per-department surgical
# procedures of each table cell, both before and after the exclusions of the
# rate definition, and decide which cells the reference may print. A cell's
# SSIs are never an input: the rule protects the SSIs by testing the procedures.

ssi_min_procedures <- 16L

#' Whether x is a vector of counts: numeric (not logical), free of NA, finite,
#' non-negative, and whole within the integer range. Refused rather than coerced
#' so a summing join upstream is named, not silently absorbed or turned into a
#' bare NA where a condition was expected.
#' @noRd
.ssi_is_count <- function(x) {
  is.numeric(x) && !is.logical(x) && !anyNA(x) && all(is.finite(x)) &&
    all(x >= 0) && !anyNA(as.integer(x)) && all(x == as.integer(x))
}

#' The department test of the minimum-cell rule (the §13.10.4 conditions that do
#' not concern the cell's own size): TRUE when at least 3 departments contribute,
#' none holds more than half the procedures, and the departments beyond the two
#' largest together reach at least 10% of the largest one's count — the p% rule at
#' p = 10 — and FALSE otherwise. `department_counts` is the positive counts, the
#' zero departments already left out. It runs in double: doubling the largest and
#' scaling the rest beyond the two largest by ten can pass the integer maximum,
#' where integer overflow yields NA where a logical is needed. Doubling is always
#' exact, and every whole count below 2^53, where double still holds all integers,
#' decides exactly — far above any tally of records a caller can build. The
#' caller's minimum on the total is its own concern, not part of this test.
#' @noRd
.passes_department_test <- function(department_counts) {
  # Read the counts as doubles against whole values, never coercing first: the test's
  # arithmetic runs in doubles and so has no integer range to respect, and a whole count
  # is a legitimate count whether or not it fits the integer range, while NA, a negative,
  # or a fraction names a malformed tally upstream and is refused, not turned into a bare
  # NA where a logical is expected.
  if (!is.numeric(department_counts) || is.logical(department_counts) ||
      anyNA(department_counts) || !all(is.finite(department_counts)) ||
      any(department_counts < 0) || any(department_counts != floor(department_counts))) {
    rlang::abort(
      "The department test needs a count of records per department.",
      class = "neoipcr_department_test_count",
      .internal = TRUE)
  }
  if (length(department_counts) < 3L) {
    return(FALSE)
  }
  total <- sum(as.numeric(department_counts))
  largest <- as.numeric(sort(department_counts, decreasing = TRUE))
  # The largest department may hold exactly half.
  if (2 * largest[1] > total) {
    return(FALSE)
  }
  # The departments beyond the two largest together reach at least 10% of the
  # largest: their sum times 10 reaches the largest department's count.
  rest_beyond_two <- max(total - largest[1] - largest[2], 0)
  rest_beyond_two * 10 >= largest[1]
}

#' The four conditions of the minimum cell as one test over a cell's procedures
#' per contributing department: at least 16 of them, from at least 3 departments,
#' none contributing more than half, and the departments beyond the two largest
#' together at least 10% of the largest one's — the p% rule of statistical
#' disclosure control at p = 10. `procedures` is the per-department counts after
#' the exclusions have left; `before` is the cell's procedures before them, and a
#' cell whose procedures all left counts below the minimum, not empty. When
#' `before` is omitted it is taken as the procedures that remain, which makes a
#' cell empty exactly where it has none.
#' @noRd
ssi_cell_class <- function(procedures, before = NULL) {
  if (!.ssi_is_count(procedures)) {
    rlang::abort(
      "The minimum cell needs a count of procedures per department.",
      class = "neoipcr_ssi_min_cell_count",
      .internal = TRUE)
  }
  if (is.null(before)) {
    before <- sum(as.integer(procedures[procedures > 0L]))
  } else if (!.ssi_is_count(before) || length(before) != 1L) {
    rlang::abort(
      "The procedures before the exclusions must be a single count of procedures.",
      class = "neoipcr_ssi_min_cell_count",
      .internal = TRUE)
  }
  procedures <- procedures[procedures > 0L]
  procedures <- stats::setNames(as.integer(procedures), names(procedures))
  if (before <= 0L) {
    # An empty cell has no surgical procedure before the exclusions. It needs
    # no protection, counts as no suppressed cell, makes no other cell
    # suppressed, and joins no pool.
    return("empty")
  }
  if (length(procedures) == 0L) {
    # Procedures before the exclusions and none left: a cell below the minimum,
    # whose SSIs present at surgery are withheld with it.
    return("below")
  }
  # The cell's own minimum on its total, beside the department test's conditions
  # on the positive counts.
  total <- sum(as.numeric(procedures))
  if (total < ssi_min_procedures) {
    return("below")
  }
  if (.passes_department_test(procedures)) {
    "open"
  } else {
    "below"
  }
}

#' Refuse a record-and-department frame the record form cannot read: a record or a stay
#' department that is missing, the two vectors of unequal length, or a type that is neither
#' an identifier nor a number. Refused as the counts form refuses a count, so a malformed
#' join upstream is named, not read as a department with fewer records than it has.
#' @noRd
.assert_department_ids <- function(patient_key, department_key) {
  if (length(patient_key) != length(department_key) ||
      anyNA(patient_key) || anyNA(department_key) ||
      !(is.numeric(patient_key) || is.character(patient_key)) ||
      !(is.numeric(department_key) || is.character(department_key))) {
    rlang::abort(
      "The department test needs a record and a stay department per row.",
      class = "neoipcr_department_test_count",
      .internal = TRUE)
  }
  invisible(TRUE)
}

#' The §13.10.4 department test over patient records read as sets, where a record can
#' lie in more than one department. The counts form above tests independent counts; here
#' a record with stays in 2 or 3 departments would otherwise count toward each, so a
#' single record lying in 3 departments would pass on its own. `patient_key` and
#' `department_key` are two vectors of equal length, one entry per record-and-stay
#' department, so a record with stays in 3 departments stands in 3 of those entries. The
#' records span at least 3 departments only where, leaving the records of any one
#' department out, the records of at least 2 other departments remain, and that means at
#' least 2 distinct records: one record lying in 2 of the others is one patient's stay
#' pair, not the records of 2 others. That is the reason the rule gives (§13.11.1), that
#' a department leaving out its own records there still has those of 2 others left. With
#' one department per record, dropping any one leaves a record in every other, so the
#' condition is exactly `length >= 3`, the counts form's first condition.
#' @noRd
.records_span_3_departments <- function(patient_key, department_key) {
  .assert_department_ids(patient_key, department_key)
  if (length(patient_key) == 0L) {
    return(FALSE)
  }
  departments <- unique(department_key)
  if (length(departments) < 3L) {
    return(FALSE)
  }
  all_records <- unique(patient_key)
  for (d in departments) {
    # The records this department contributes leave entirely; what remains must be
    # the records of at least 2 other departments — at least 2 distinct records and
    # 2 departments among them, since one record lying in 2 departments is one
    # patient's stay pair, not the records of 2 others. Those departments are
    # never this one.
    remaining <- setdiff(all_records, patient_key[department_key == d])
    if (length(remaining) < 2L ||
        length(unique(department_key[patient_key %in% remaining])) < 2L) {
      return(FALSE)
    }
  }
  TRUE
}

#' Whether a region's records spread over enough distinct records to publish openly
#' (§13.10.4, read as sets): the records span at least 3 departments, no department holds
#' more than half of the distinct records, and the records beyond the 2 largest departments
#' together reach at least 10% of the largest department's records. A department's part is
#' its distinct records, so a record with stays in 2 of them counts in both parts but once
#' toward the distinct total, which is why the part beyond the 2 largest is the records
#' outside those departments and not their counts subtracted from the total. Runs in double.
#' @noRd
.passes_record_department_test <- function(patient_key, department_key) {
  .assert_department_ids(patient_key, department_key)
  if (length(patient_key) == 0L) {
    return(FALSE)
  }
  if (!.records_span_3_departments(patient_key, department_key)) {
    return(FALSE)
  }
  pairs <- unique(data.frame(patient_key = patient_key, department_key = department_key))
  # Count each department's records in the department's first-appearance order, so
  # `parts` and the department labels stand in the same order and `by_size` indexes
  # both alike: a sorted `table()` would put `parts` in a different order than the
  # labels it is applied to below, and the two largest would be the wrong pair.
  dept_levels <- unique(pairs$department_key)
  parts <- as.numeric(table(factor(pairs$department_key, levels = dept_levels)))
  total <- length(unique(patient_key))
  if (2 * max(parts) > total) {
    return(FALSE)
  }
  by_size <- order(parts, decreasing = TRUE)
  top_size <- parts[by_size[1]]
  second_size <- parts[by_size[2]]
  # Where a part ties for the two largest, more than one pair stands as "the 2
  # largest" and the pairs can leave different records outside. The residue is
  # then the smallest an admissible pair leaves: the clause withholds whenever
  # an admissible pair would withhold, and one frame decides alike in every
  # row order. With no tie there is one pair and the minimum is it. A pair of
  # departments leaves total - |A| - |B| + |A ∩ B| records outside, so one
  # crossprod() of the records-by-department incidence over the admissible
  # departments settles every admissible pair at once: the entries are the
  # overlaps |A ∩ B| and the diagonal the parts. The incidence carries only
  # the records with a stay in an admissible department, as the records
  # outside all of them add nothing to any overlap.
  top_idx <- which(parts == top_size)
  sec_idx <- which(parts == second_size)
  cols <- if (second_size == top_size) top_idx else c(top_idx, sec_idx)
  in_cols <- pairs$department_key %in% dept_levels[cols]
  admissible_dept <- factor(pairs$department_key[in_cols],
                            levels = dept_levels[cols])
  overlaps <- crossprod(table(pairs$patient_key[in_cols], admissible_dept))
  sizes <- parts[cols]
  residues <- total - outer(sizes, sizes, "+") + as.numeric(overlaps)
  # Only the pairs that can stand as the 2 largest enter the minimum: two tied
  # second-largest parts can leave fewer records outside than any admissible
  # pair, and counting that pair would withhold where the rule publishes.
  admissible <- if (second_size == top_size) {
    upper.tri(residues)
  } else {
    mask <- matrix(FALSE, length(cols), length(cols))
    mask[1, -1] <- TRUE
    mask
  }
  rest <- min(residues[admissible])
  rest * 10 >= max(parts)
}

#' The union of several cells as one cell — "meet the minimum together," and a
#' pool's cell: a department's procedures across the cells are the sum (the cells
#' partition the procedures, a procedure belongs to exactly one cell and one
#' department). Takes the cells as per-department count vectors.
#' @noRd
ssi_union_of_counts <- function(counts) {
  if (length(counts) == 0L) {
    return(integer(0))
  }
  departments <- unlist(lapply(counts, names), use.names = FALSE)
  values <- unlist(counts, use.names = FALSE)
  by_department <- split(as.integer(values), departments)
  out <- vapply(by_department, sum, integer(1L), USE.NAMES = FALSE)
  stats::setNames(as.integer(out), names(by_department))
}

#' The counts of a cell that a subset of its printed cells does not already show:
#' `total` less `shown`, department by department, dropping departments left at
#' zero. A withheld cell that prints descendants hides only this residue, because
#' a reader subtracts the shown counts from a printed total. In a partitioned
#' table, `shown` never holds a department absent from `total`; when `shown` is
#' empty, all of `total` remains.
#' @noRd
.ssi_counts_minus <- function(total, shown) {
  if (length(shown) == 0L) {
    return(total)
  }
  departments <- names(total)
  shown_aligned <- shown[departments]
  shown_aligned[is.na(shown_aligned)] <- 0L
  remaining <- as.integer(total) - as.integer(shown_aligned)
  keep <- remaining > 0L
  stats::setNames(remaining[keep], departments[keep])
}

#' Whether two per-department count vectors agree over the union of their
#' departments, the entries one side omits read as zero: a department one cell
#' lists at zero and the other omits describes the same procedures, so a name-set
#' equality would call unlike what is the same. Returns NULL when they agree, else
#' the first department that differs with each side's value, as `left` and `right`.
#' @noRd
.ssi_counts_union_mismatch <- function(left, right) {
  departments <- union(names(left), names(right))
  left_aligned <- as.numeric(left[departments])
  right_aligned <- as.numeric(right[departments])
  left_aligned[is.na(left_aligned)] <- 0
  right_aligned[is.na(right_aligned)] <- 0
  bad <- which(left_aligned != right_aligned)
  if (length(bad) == 0L) {
    return(NULL)
  }
  list(department = departments[[bad[[1L]]]],
       left = left_aligned[[bad[[1L]]]],
       right = right_aligned[[bad[[1L]]]])
}

#' Whether a parent cell's per-department counts equal the sum of its partition
#' children's in one column. Returns NULL when they agree, else the first
#' department that differs with the parent's count and the children's sum.
#' `counts_map` gives each cell's counts for the column, named by cell id.
#' @noRd
.ssi_partition_mismatch <- function(parent_counts, children, counts_map) {
  children_sum <- ssi_union_of_counts(lapply(children, function(c) counts_map[[c]]))
  mismatch <- .ssi_counts_union_mismatch(parent_counts, children_sum)
  if (is.null(mismatch)) {
    return(NULL)
  }
  list(department = mismatch$department,
       parent = mismatch$left,
       children = mismatch$right)
}

#' The candidate a growing set takes next: the one whose counts have the fewest
#' total among those with which the set would meet the minimum, or, where none
#' would, the one with the fewest total. Ties break on `candidate_tie`, which a
#' caller gives either as one numeric vector (the cell order, as in the pool and the
#' strata step) or as a data frame of integer columns to break on in turn (as in the
#' cascade, where the leaked cells span two groups and no single number is enough);
#' `order()` then falls to the candidate's position only where every column ties,
#' which a total tie key prevents. The data frame's columns are passed unnamed, so a
#' column name can never be matched to one of `order()`'s own arguments.
#' @noRd
ssi_pick_to_meet <- function(aggregate, candidate_rows, candidate_tie,
                             candidate_counts) {
  meets <- vapply(
    seq_along(candidate_counts),
    function(i) identical(
      ssi_cell_class(ssi_union_of_counts(
        c(list(aggregate), list(candidate_counts[[i]])))),
      "open"),
    logical(1L))
  taken <- if (any(meets)) which(meets) else seq_along(candidate_counts)
  totals <- vapply(candidate_counts[taken], sum, numeric(1L))
  tie <- if (is.data.frame(candidate_tie)) {
    unname(as.list(candidate_tie[taken, , drop = FALSE]))
  } else {
    list(candidate_tie[taken])
  }
  ord <- do.call(order, c(list(totals), tie))
  candidate_rows[[taken[[ord[[1L]]]]]]
}

#' A position-independent total tie key over a set of cells: the owning group's order
#' rank, then the kind (a group before its strata, the remainder last), then the cell's
#' own order. Every column is a number, so none ties on a string prefix (an order of 2
#' against 10), and the frame's checks refuse two siblings with one order number
#' (§13.9.2 for a group, §13.10.2 item 4 for a stratum), so no two cells the cascade
#' chooses among tie on all three and its choice never falls to the frame's row order.
#' The `cell_*` are the per-cell vectors the decision
#' keyed by cell identifier.
#' @noRd
ssi_tie_key <- function(cells, cell_kind, cell_parent, cell_order) {
  # Rank, not the raw value, so the columns compare numerically and never tie on a
  # string prefix (an order of 2 against 10). Equal group order rank, kind and order
  # number cannot co-occur for two cells the cascade chooses among: for two cells of one
  # family that is two siblings with one order number, and for two cells under groups of
  # one order rank it is two groups sharing an order — each refused by the frame's checks.
  group_order <- cell_order[ifelse(cell_kind[cells] == "group",
                                   cells, cell_parent[cells])]
  data.frame(
    group_rank = match(group_order, sort(unique(group_order))),
    kind = as.integer(ifelse(
      cell_kind[cells] == "group", 1L,
      ifelse(cell_kind[cells] == "stratum", 2L, 3L))),
    order = as.numeric(cell_order[cells]),
    stringsAsFactors = FALSE)
}

#' The decision over one SSI rate table. `rows` describes the table's cells:
#' columns `row` (a stable id), `kind` ("overall", "depth", "group", "stratum",
#' "remainder"), `parent` (NA for the overall row, the overall row for its groups
#' and depths, the group for its strata and one remainder), `order` (a finite number
#' for the fixed group order, the stratum number, and the remainder's last position
#' within its group), `department`, `procedures` (per department after the
#' exclusions), and optionally `procedures_before_exclusions` (per department before
#' them, defaulting to `procedures`). One row per cell and contributing department,
#' departments at zero omitted, exactly one row per cell and department, and no NA
#' department.
#' `joined_groups` names the group cells that the table of the operations joins into
#' one row (§13.9.3): such a group counts as below the minimum here too, whatever its
#' procedures.
#' Returns one row per cell: `status` ("printed", "withheld", "pooled", "empty"),
#' `is_pool` (the cell sits in the pooled row), and `shows_footnote` (the
#' remainder's number of procedures may print).
#' @section Refusals: A malformed frame is refused by name rather than run, so a
#' disclosure check never fails open on it. The frame must hold exactly one overall row,
#' or `neoipcr_ssi_min_overall` refuses it and names the rows marked overall. A count
#' that is not a count of procedures is refused by `neoipcr_ssi_min_cell_count`. A
#' partitioning cell whose children do not sum to it, and a depth whose counts are not
#' the overall row's, are refused by `neoipcr_ssi_min_partition`, in the after-exclusions
#' and the before-exclusions column alike. Everything else is refused by
#' `neoipcr_ssi_min_rows`: a missing required column; a missing or empty cell identifier,
#' named by its position; an `order` that is not a finite number, the overall row and the
#' depths included; a cell whose procedures exceed its procedures before the exclusions;
#' a row with no department, or one department given twice for a cell; a kind the
#' decision does not handle; an identifier used by two cells; a missing, dangling or
#' cyclic parent, or an illegal parent-child kind; the overall row naming a parent; a
#' second remainder under one group; and two siblings sharing one order number (§13.9.2
#' for a group, §13.10.2 item 4 for a stratum), the depths excepted, which would otherwise
#' leave the cascade's choice among them to the frame's row order.
#' @noRd
decide_ssi_disclosure <- function(rows, joined_groups = character()) {
  required <- c("row", "kind", "parent", "order", "department", "procedures")
  if (!all(required %in% names(rows))) {
    rlang::abort(
      "`rows` must carry the columns row, kind, parent, order, department, and procedures.",
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  if (!("procedures_before_exclusions" %in% names(rows))) {
    rows$procedures_before_exclusions <- rows$procedures
  }
  # Read the string and order columns by their labels once, here at the entry. A
  # factor stores labels separately from its integer codes, so `identical()` and
  # positional matching can read a code, `order(factor)` can sort by insertion
  # order, and `nzchar()` can fail on a column that looks like a character vector.
  # The order column is turned to its numbers, but a column that already holds them
  # is read as itself: rendering it through `as.character` and back would round a
  # number to the 15 significant digits that call prints, collapsing two order
  # numbers that differ only past those digits (the double `0.1 + 0.2` against `0.3`)
  # into one the frame would then refuse as a shared number.
  rows$row <- as.character(rows$row)
  rows$parent <- as.character(rows$parent)
  rows$kind <- as.character(rows$kind)
  rows$department <- as.character(rows$department)
  order_values <- suppressWarnings(
    if (is.numeric(rows$order) || is.integer(rows$order)) {
      as.numeric(rows$order)
    } else {
      as.numeric(as.character(rows$order))
    })
  # A cell needs a usable identifier before anything keyed on it is checked. The
  # row frame's contract already requires one; refusing it here, named by position
  # since a missing identifier has no name to show, keeps an NA id from being read
  # as the literal name "NA" in the duplicate check below and from a misleading
  # count refusal deeper in the per-cell classification, and an empty id from
  # standing silently for a cell.
  bad_id <- which(is.na(rows$row) | !nzchar(rows$row))
  if (length(bad_id) > 0L) {
    rlang::abort(
      paste0(
        "The row at position ", bad_id[[1L]],
        " has a missing or empty identifier; every row needs one."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  bad_order <- which(!is.finite(order_values))
  if (length(bad_order) > 0L) {
    rlang::abort(
      paste0(
        "The cell `", rows$row[bad_order[[1L]]],
        "` has an order that is not a finite number."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  rows$order <- order_values
  if (!.ssi_is_count(rows$procedures) ||
      !.ssi_is_count(rows$procedures_before_exclusions)) {
    bad_count <- which(!vapply(
      seq_len(nrow(rows)),
      function(i) .ssi_is_count(rows$procedures[i]) &&
                    .ssi_is_count(rows$procedures_before_exclusions[i]),
      logical(1L)))
    # A non-numeric column on an empty frame fails the whole-vector check with no
    # row to name; there the general message stands, and the offending cell is
    # named wherever a row actually carries a bad count.
    if (length(bad_count) == 0L) {
      rlang::abort(
        "Every row count must be a count of procedures.",
        class = "neoipcr_ssi_min_cell_count",
        .internal = TRUE)
    }
    rlang::abort(
      paste0(
        "The cell `", rows$row[bad_count[[1L]]],
        "` has a count that is not a count of procedures."),
      class = "neoipcr_ssi_min_cell_count",
      .internal = TRUE)
  }
  if (anyNA(rows$department)) {
    rlang::abort(
      paste0(
        "The cell `", unique(rows$row[is.na(rows$department)][[1L]]),
        "` has a row with no department; one row per department is required."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  # A separator that cannot appear in a cell id or a department: joining with a
  # space would let one id-and-department pair collide with another across the
  # boundary and misreport a duplicate that is not there.
  duplicated_cell <- duplicated(paste0(rows$row, "\u001f", rows$department))
  if (any(duplicated_cell)) {
    rlang::abort(
      paste0(
        "The cell `", unique(rows$row[duplicated_cell][[1L]]),
        "` has two rows for one department; the procedures must be summed upstream."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  # Only the five kinds the decision handles are accepted. A row of any other kind
  # is governed by none of the rules and would print by default, so a disclosure
  # check would fail open on a malformed table; it is refused here by name, as a
  # bad department or a dangling parent is.
  bad_kind <- rows$row[!rows$kind %in%
                         c("overall", "depth", "group", "stratum", "remainder")]
  if (length(bad_kind) > 0L) {
    rlang::abort(
      paste0(
        "The cell `", unique(bad_kind)[[1L]],
        "` has a kind the decision does not handle."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  # A cell may appear in several department rows, but not under a second kind,
  # parent, or order. Distinct such signatures under one identifier would collapse
  # under `unique(rows$row)` and let one cell's kind, counts, or parent stand for
  # another's.
  cell_signatures <- unique(rows[c("row", "kind", "parent", "order")])
  duplicated_signature <- which(duplicated(cell_signatures$row))
  if (length(duplicated_signature) > 0L) {
    rlang::abort(
      paste0(
        "The identifier `", cell_signatures$row[[duplicated_signature[[1L]]]],
        "` is used by more than one cell; every cell needs its own identifier."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  overall_rows <- unique(rows$row[rows$kind == "overall"])
  if (length(overall_rows) != 1L) {
    found <- if (length(overall_rows) == 0L) {
      "none"
    } else {
      paste0("`", overall_rows, "`", collapse = ", ")
    }
    rlang::abort(
      paste0(
        "`rows` must hold exactly one overall row, but found ",
        length(overall_rows), " (", found, ")."),
      class = "neoipcr_ssi_min_overall",
      .internal = TRUE)
  }
  overall <- overall_rows[[1]]
  # The overall row is the table's root, so its parent must be missing. Allowing it
  # to name a cell would leave a cycle that the walks below the root cannot see,
  # because they stop when they reach the overall row.
  overall_with_parent <- rows$parent[rows$kind == "overall"]
  if (any(!is.na(overall_with_parent) & nzchar(overall_with_parent))) {
    rlang::abort(
      paste0(
        "The cell `", overall,
        "` has a parent; the overall row must stand alone."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }

  # The exclusions only ever remove procedures, so a row cannot hold more after
  # them than before, and every non-overall cell must name a parent that is a
  # cell of this table: a dangling or missing parent makes the cascade's ancestor
  # walk and family totals read a cell that does not exist. Each abort names the
  # offending cell rather than let it vanish into the suppression logic.
  if (any(rows$procedures > rows$procedures_before_exclusions)) {
    bad_before <- unique(rows$row[rows$procedures > rows$procedures_before_exclusions])
    rlang::abort(
      paste0(
        "The cell `", bad_before[[1L]],
        "` has more procedures after the exclusions than before them."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  cell_ids <- unique(rows$row)
  orphan <- rows$row[rows$kind != "overall" &
                       (is.na(rows$parent) | !nzchar(rows$parent))]
  if (length(orphan) > 0L) {
    rlang::abort(
      paste0(
        "The cell `", unique(orphan)[[1L]],
        "` has no parent; only the overall row may."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  dangling <- rows$row[rows$kind != "overall" & !is.na(rows$parent) &
                         nzchar(rows$parent) & !rows$parent %in% cell_ids]
  if (length(dangling) > 0L) {
    rlang::abort(
      paste0(
        "The cell `", unique(dangling)[[1L]],
        "` names a parent that is not in the table."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }

  cell_rows <- unique(rows$row)
  cell_at <- match(cell_rows, rows$row)
  cell_kind <- rows$kind[cell_at]
  cell_parent <- rows$parent[cell_at]
  cell_order <- rows$order[cell_at]
  names(cell_kind) <- names(cell_parent) <- names(cell_order) <- cell_rows
  # A parent cycle passes the orphan and dangling checks because every name in
  # the chain exists. Each non-overall cell's ancestors are walked once, and a
  # repeated cell is refused before the cascade's descent can repeat it forever.
  for (cell in cell_rows[cell_kind != "overall"]) {
    seen <- cell
    current <- cell_parent[[cell]]
    while (!identical(current, overall)) {
      if (current %in% seen) {
        rlang::abort(
          paste0(
            "The cell `", cell,
            "` has a parent cycle; every cell must lead to the overall row."),
          class = "neoipcr_ssi_min_rows",
          .internal = TRUE)
      }
      seen <- c(seen, current)
      current <- cell_parent[[current]]
    }
  }
  # The disclosure rules place each kind at one level: the overall row holds groups
  # and depths, a group holds strata and its one remainder, and strata, remainders,
  # and depths hold nothing. Every parent-child pair is checked against those legal
  # parent-kind and child-kind combinations.
  for (cell in cell_rows[cell_kind != "overall"]) {
    parent <- cell_parent[[cell]]
    allowed <- (identical(cell_kind[[parent]], "overall") &&
                  cell_kind[[cell]] %in% c("group", "depth")) ||
                (identical(cell_kind[[parent]], "group") &&
                  cell_kind[[cell]] %in% c("stratum", "remainder"))
    if (!allowed) {
      rlang::abort(
        paste0(
          "The cell `", cell, "` cannot stand beneath the ",
          cell_kind[[parent]], " row."),
        class = "neoipcr_ssi_min_rows",
        .internal = TRUE)
    }
  }
  # A group has one remainder: the procedures that fall outside all of its strata.
  # Several remainder cells under one group would leave the remainder rule without
  # one cell whose footnote and withholding state it governs.
  for (group in cell_rows[cell_kind == "group"]) {
    remainders <- cell_rows[cell_parent == group & cell_kind == "remainder"]
    if (length(remainders) > 1L) {
      rlang::abort(
        paste0(
          "The cell `", group, "` has ", length(remainders),
          " remainder cells; a group has at most one."),
        class = "neoipcr_ssi_min_rows",
        .internal = TRUE)
    }
  }
  # A cell's order number is unique among its siblings (§13.9.2 fixes a group's place,
  # §13.10.2 item 4 a stratum's number). Two cells under one parent with the same order
  # would make the cascade's choice between them, and the order it fixes for the frame's
  # rows, fall to the frame's row order rather than the table. The depths are exempt
  # because no total partitions them and none is ever a candidate the cascade chooses
  # among; the overall row has no siblings at all, so it joins no collision and its parent
  # is never read. The check reads each order number as the number it is, one parent at a
  # time, so two that differ only past the digits a decimal formatter would show are not
  # read as one.
  sibling_cells <- cell_rows[cell_kind != "depth" & cell_kind != "overall"]
  shared <- NULL
  for (parent in unique(cell_parent[sibling_cells])) {
    at_parent <- sibling_cells[cell_parent[sibling_cells] == parent]
    orders <- as.numeric(cell_order[at_parent])
    dup_i <- which(duplicated(orders))
    if (length(dup_i) > 0L) {
      first <- min(match(at_parent[dup_i], cell_rows))
      if (is.null(shared) || first < shared$first) {
        order_i <- as.numeric(cell_order[[at_parent[[dup_i[[1L]]]]]])
        shared <- list(
          parent = parent,
          order = cell_order[[at_parent[[dup_i[[1L]]]]]],
          colliders = at_parent[orders == order_i],
          first = first)
      }
    }
  }
  if (!is.null(shared)) {
    rlang::abort(
      paste0(
        "The cells ", paste(paste0("`", shared$colliders, "`"), collapse = " and "),
        " under the ", cell_kind[[shared$parent]], " `", shared$parent,
        "` share the order ", shared$order,
        "; order numbers are unique among a cell's siblings."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  cell_counts <- lapply(
    cell_rows,
    function(r) {
      i <- rows$row == r
      stats::setNames(as.integer(rows$procedures[i]), rows$department[i])
    })
  names(cell_counts) <- cell_rows
  cell_before <- vapply(
    cell_rows,
    function(r) sum(as.numeric(rows$procedures_before_exclusions[rows$row == r])),
    numeric(1L))
  cell_before_counts <- lapply(
    cell_rows,
    function(r) {
      i <- rows$row == r
      stats::setNames(
        as.integer(rows$procedures_before_exclusions[i]), rows$department[i])
    })
  names(cell_before_counts) <- cell_rows
  cell_class <- vapply(
    cell_rows,
    function(r) ssi_cell_class(cell_counts[[r]], before = cell_before[[r]]),
    character(1L))
  # The minimum cell governs overall rows, groups, strata, and the remainder.
  # Depths ride their overall row.
  governed_by_min <- cell_kind %in% c("overall", "group", "stratum", "remainder")
  status <- stats::setNames(
    ifelse(cell_class == "empty", "empty",
           ifelse(cell_class == "open" | !governed_by_min, "printed",
                  "withheld")),
    cell_rows)
  is_pool <- stats::setNames(rep(FALSE, length(cell_rows)), cell_rows)

  # On a partitioning table each group's procedures are exactly its strata and
  # remainder, and the groups' procedures are exactly the overall row's,
  # department by department — the strata exclude one another, every procedure
  # falls in one group, and a group's procedures in no stratum are its remainder.
  # The same holds of the counts before the exclusions. The depth cells are
  # exempt: each is a share of the overall row's procedures, not a part of them.
  # The cascade sums these children to decide what to withhold, so a table whose
  # rows do not add up is refused here by name, as a bad department or a dangling
  # parent is. A cell with no partition children — a group not broken into strata,
  # which is all its procedures standing as a single remainder, or an overall row
  # with no groups — is not checked against children it does not have: the cascade
  # never descends into a childless cell, so such a cell cannot give a withheld one
  # back.
  # The parent-to-children map over the partitioning cells (the depth cells aside,
  # which ride the overall block), derived once here and reused by the cascade's
  # descent and family totals below.
  children <- split(
    rows$row[rows$kind != "depth"], rows$parent[rows$kind != "depth"])
  children <- lapply(children, unique)
  partition_of <- function(cell, kinds) {
    kids <- children[[cell]]
    if (is.null(kids)) {
      character(0)
    } else {
      kids[cell_kind[kids] %in% kinds]
    }
  }
  partition_checks <- list()
  for (grp in cell_rows[cell_kind == "group"]) {
    kids <- partition_of(grp, c("stratum", "remainder"))
    if (length(kids) == 0L) {
      next
    }
    partition_checks[[length(partition_checks) + 1L]] <-
      list(cell = grp, children = kids, counts = cell_counts,
           column = "procedures")
    partition_checks[[length(partition_checks) + 1L]] <-
      list(cell = grp, children = kids, counts = cell_before_counts,
           column = "procedures before the exclusions")
  }
  overall_groups <- partition_of(overall, "group")
  if (length(overall_groups) > 0L) {
    partition_checks[[length(partition_checks) + 1L]] <-
      list(cell = overall, children = overall_groups, counts = cell_counts,
           column = "procedures")
    partition_checks[[length(partition_checks) + 1L]] <-
      list(cell = overall, children = overall_groups, counts = cell_before_counts,
           column = "procedures before the exclusions")
  }
  for (check in partition_checks) {
    mismatch <- .ssi_partition_mismatch(
      check$counts[[check$cell]], check$children, check$counts)
    if (!is.null(mismatch)) {
      rlang::abort(
        paste0(
          "The cell `", check$cell, "` has ", mismatch$parent, " ",
          check$column, " for department `", mismatch$department,
          "`, but its children sum to ", mismatch$children, "."),
        class = "neoipcr_ssi_min_partition",
        .internal = TRUE)
    }
  }

  # A depth holds the overall row's procedures as its own denominator (§13.10.2),
  # so its counts equal the overall row's — department by department, and in the
  # counts before the exclusions too. It is exempt from the partition check above,
  # since the depths ride the overall row rather than partition it; this is the
  # check that holds that equality, refused here by name as a partition whose
  # children do not add up is. A real table has no depth empty beside a full one.
  for (depth in cell_rows[cell_kind == "depth"]) {
    after <- .ssi_counts_union_mismatch(cell_counts[[overall]], cell_counts[[depth]])
    if (!is.null(after)) {
      rlang::abort(
        paste0(
          "The depth `", depth, "` has ", after$right,
          " procedures for department `", after$department,
          "`, but the overall row has ", after$left, "."),
        class = "neoipcr_ssi_min_partition",
        .internal = TRUE)
    }
    before <- .ssi_counts_union_mismatch(
      cell_before_counts[[overall]], cell_before_counts[[depth]])
    if (!is.null(before)) {
      rlang::abort(
        paste0(
          "The depth `", depth, "` has ", before$right,
          " procedures before the exclusions for department `",
          before$department, "`, but the overall row has ", before$left, "."),
        class = "neoipcr_ssi_min_partition",
        .internal = TRUE)
    }
  }

  # The overall row is this table's total; the depths hold its procedures as their
  # own denominator, so they cannot split from it. An open overall row prints and
  # the table proceeds. A withheld overall row withholds every row beneath it that
  # would otherwise print — its groups, strata, remainders and depths alike —
  # because a printed one would give the withheld overall row's SSIs back less the
  # rest, which §13.10.4 forbids: where the overall cell is suppressed, the
  # reference withholds every figure that counts the SSIs apart. A cell with no
  # procedure is empty, not suppressed (§13.10.4: an empty cell counts as no
  # suppressed cell), so it stays empty and shows 0 procedures and no rate. An
  # empty overall row pools and cascades nothing and returns every cell empty,
  # since the partition check above guarantees no cell carries a procedure the
  # overall row does not.
  if (!identical(status[[overall]], "printed")) {
    if (identical(status[[overall]], "withheld")) {
      print_below <- cell_rows[cell_rows != overall &
                                 status[cell_rows] == "printed"]
      status[print_below] <- "withheld"
    }
    return(ssi_result(cell_rows, cell_kind, cell_parent, cell_order, status,
                      is_pool, cell_class))
  }

  # Pooling of the groups below the minimum: the pool grows by the partner that
  # takes it to the minimum, or by the smallest where none would, until it meets
  # the minimum or holds every group with procedures. A pool holding every group
  # — which is also the fate of a lone below-minimum group — prints no row of its
  # own and forms none; the cascade then withholds its members rather than print
  # counts no pool protects.
  groups <- cell_rows[cell_kind == "group"]
  groups <- groups[order(cell_order[groups])]
  status[groups[groups %in% joined_groups & status[groups] == "printed"]] <-
    "withheld"
  seeds <- groups[status[groups] == "withheld"]
  if (length(seeds) > 0L) {
    pool <- seeds
    repeat {
      pool_union <- ssi_union_of_counts(
        lapply(pool, function(r) cell_counts[[r]]))
      pool_before <- sum(cell_before[pool])
      if (identical(ssi_cell_class(pool_union, before = pool_before),
                    "open")) {
        break
      }
      outside <- setdiff(groups, pool)
      outside <- outside[cell_class[outside] != "empty"]
      if (length(outside) == 0L) {
        break
      }
      take <- ssi_pick_to_meet(
        pool_union, outside, cell_order[outside],
        lapply(outside, function(r) cell_counts[[r]]))
      pool <- c(pool, take)
    }
    pool_union <- ssi_union_of_counts(
      lapply(pool, function(r) cell_counts[[r]]))
    pool_before <- sum(cell_before[pool])
    groups_with_procedures <- groups[cell_class[groups] != "empty"]
    if (!all(groups_with_procedures %in% pool) &&
        identical(ssi_cell_class(pool_union, before = pool_before),
                  "open")) {
      status[pool] <- "pooled"
      is_pool[pool] <- TRUE
      # A pooled group shows no strata and no remainder footnote: the pool
      # replaces the group rows, the strata beneath them included.
      pooled_kids <- unique(rows$row[rows$parent %in% pool &
                                       rows$kind %in% c("stratum", "remainder")])
      status[pooled_kids] <- "pooled"
    }
  }

  # Strata and remainder of every printed group row: every stratum below the
  # minimum is withheld; the remainder counts among the withheld cells as soon
  # as any stratum of its group is withheld, and a remainder below the minimum
  # starts that withholding on its own; further strata join, the smallest first
  # (ties by stratum number), until the withheld cells meet the minimum together
  # or every stratum with procedures is withheld. The open strata each printed group's
  # step joined to close its total are kept by group, for the cascade to release if it
  # later withholds that group; the below strata are not kept, being withheld anyway.
  step_withheld <- stats::setNames(list(), character(0))
  for (group in groups[status[groups] == "printed"]) {
    kid_rows <- unique(rows$row[rows$parent == group &
                                  rows$kind %in% c("stratum", "remainder")])
    kid_rows <- kid_rows[order(cell_order[kid_rows])]
    strata_only <- kid_rows[cell_kind[kid_rows] == "stratum"]
    below_strata <- strata_only[cell_class[strata_only] == "below"]
    withheld <- below_strata
    remainder <- kid_rows[cell_kind[kid_rows] == "remainder"]
    if (length(remainder) == 1L && !identical(status[[remainder]], "empty") &&
        (identical(cell_class[[remainder]], "below") || length(below_strata) > 0L)) {
      withheld <- c(withheld, remainder)
    }
    if (length(withheld) == 0L) {
      next
    }
    # The below strata and remainder are withheld by the minimum rule whatever the
    # group's total. Only the open strata joined below to close that total are owed to
    # the group printing, so only they are kept, by group, for the cascade to release
    # when it later withholds the group. A below stratum or remainder stays withheld
    # whichever way its group was withheld, and the cascade holds a group's remainder
    # withheld whenever any stratum of that group is, so a printed group and one withheld
    # from the start give the cascade the same hidden set (§13.10.4).
    joined <- character(0)
    repeat {
      union_counts <- ssi_union_of_counts(
        lapply(withheld, function(r) cell_counts[[r]]))
      union_before <- sum(cell_before[withheld])
      if (identical(ssi_cell_class(union_counts, before = union_before),
                    "open")) {
        break
      }
      printed <- setdiff(strata_only, withheld)
      printed <- printed[cell_class[printed] != "empty"]
      if (length(printed) == 0L) {
        break
      }
      take <- ssi_pick_to_meet(
        union_counts, printed, cell_order[printed],
        lapply(printed, function(r) cell_counts[[r]]))
      joined <- c(joined, take)
      withheld <- c(withheld, take)
    }
    status[withheld] <- "withheld"
    if (length(joined) > 0L) {
      step_withheld[[group]] <- joined
    }
  }

  # The cascade: further cells are withheld wherever a printed total would give a
  # suppressed cell back. A printed cell states a suppressed one in two ways — as
  # a printed sibling of the family whose total closes on that cell, and as a
  # printed cell beneath it whose counts are the withheld one's. A child states
  # its parent only while the printed children of that parent still add up to the
  # parent's own counts, so the descent withholds the fewest while they still do
  # and leaves the rest printed once they no longer do. Each total is then tested
  # on its own: the cells a printed total gives back are its own withheld cells,
  # each counted by what it hides — a withheld cell that still shows one of its
  # own cells hides only its counts less those printed descendants, since the
  # reader recovers the shown part from the total and the withheld remainder is
  # what is left — never over the withheld cells of an unrelated total, so a
  # group's withheld strata neither judge another group's exposure nor shield it.
  # A printed cell that leaks a total is withheld, smallest-first among those with
  # which that family's hidden set meets the minimum together, else the fewest, so
  # one total's open hidden set cannot shield another total's exposed cell. When a
  # family's hidden set already meets the minimum together it is protected and asks
  # for nothing further; when the last cell that could state it is gone the family
  # stops. The depths never join: they ride the overall block. An overall row that
  # meets the minimum always prints.
  family_of <- function(cell) {
    kind <- cell_kind[[cell]]
    if (identical(kind, "stratum") || identical(kind, "remainder")) {
      return(cell_parent[[cell]])
    }
    if (identical(kind, "group")) {
      return(overall)
    }
    NA_character_
  }
  # The printed cells a withheld cell still shows, at any depth beneath it. A cell
  # that shows one of its own cells hides only its counts less those cells, for the
  # reader subtracts the shown part from a printed total and reads the withheld
  # remainder off what stays. The kind checks refuse children beneath a stratum or
  # remainder and depths beneath a group, so printed descendants are strata or
  # remainders. The visited set keeps a malformed cycle from repeating forever; the
  # ancestor walk already refuses one.
  printed_descendant_rows <- function(root) {
    shown <- character(0)
    seen <- root
    queue <- children[[root]]
    while (length(queue) > 0L) {
      kid <- queue[[1L]]
      queue <- queue[-1L]
      if (kid %in% seen) {
        next
      }
      seen <- c(seen, kid)
      grandkids <- children[[kid]]
      if (!is.null(grandkids)) {
        queue <- c(queue, grandkids)
      }
      if (identical(status[[kid]], "printed") &&
          !identical(cell_class[[kid]], "empty")) {
        shown <- c(shown, kid)
      }
    }
    shown
  }
  # A family's printed children, the siblings from whose total a withheld leaf
  # beneath it is recovered by subtraction; withheld and empty cells are not
  # candidates, and `children` holds none of the overall row's depths.
  children_leaked <- function(family) {
    kids <- children[[family]]
    if (is.null(kids)) {
      return(character(0))
    }
    kids[status[kids] == "printed" & cell_class[kids] != "empty"]
  }
  # How much a cell adds to a hidden set when it is withheld: its own counts less
  # those of its printed descendants, which the reader subtracts from the printed
  # total.
  hidden_contribution <- function(cell) {
    .ssi_counts_minus(
      cell_counts[[cell]],
      ssi_union_of_counts(lapply(printed_descendant_rows(cell),
                                 function(k) cell_counts[[k]])))
  }
  repeat {
    # A group's remainder counts among the hidden cells as soon as any stratum of its group is
    # withheld. This step is that net, running over each group printed or withheld on every
    # pass: it withholds a printed remainder once any stratum of the group is withheld, and
    # leaves an empty or pooled one alone. For a printed group the strata step already
    # withheld the remainder beside any stratum it joined. A group the cascade withholds gives
    # up that remainder to the descent, which ranks the remainder below every stratum (each
    # stratum stands only with the remainder added) and so withholds it before any stratum of
    # the group. The case the net then acts on is a group withheld from the start: it never ran
    # the strata step, its printed strata need not sum to it so the descent skips it, and the
    # net withholds its remainder (§13.10.4). Nothing here prints a remainder again, and the
    # release reaches only the strata the strata step joined, so once withheld a remainder
    # stays withheld.
    for (group in groups) {
      group_strata <- unique(rows$row[rows$parent == group & rows$kind == "stratum"])
      if (length(group_strata) == 0L || !any(status[group_strata] == "withheld")) {
        next
      }
      group_remainder <- unique(rows$row[rows$parent == group &
                                            rows$kind == "remainder"])
      if (length(group_remainder) == 1L &&
          identical(status[[group_remainder]], "printed")) {
        status[[group_remainder]] <- "withheld"
      }
    }
    withheld_rows <- cell_rows[status == "withheld"]
    if (length(withheld_rows) == 0L) {
      break
    }

    # A printed child states its withheld parent only while the printed children
    # of that parent still add up to the parent's own counts. Withhold, one per
    # pass, the child whose withholding loses the fewest counts; once the children
    # no longer sum to it, the rest state nothing and print on.
    taken <- character(0)
    for (cell in withheld_rows) {
      if (!(cell %in% names(children)) || sum(cell_counts[[cell]]) <= 0L) {
        next
      }
      printed_kids <- children[[cell]]
      printed_kids <- printed_kids[status[printed_kids] == "printed" &
                                     cell_class[printed_kids] != "empty"]
      if (length(printed_kids) == 0L) {
        next
      }
      kids_union <- ssi_union_of_counts(
        lapply(printed_kids, function(r) cell_counts[[r]]))
      # A child states its parent only while the printed children add up to the
      # parent's own counts, department by department. The comparison reads the
      # counts over their union of departments, not the name sets, so a department
      # one side lists at zero and the other omits does not wrongly call them
      # unlike and leave the children printed, giving the parent's total back.
      own <- cell_counts[[cell]]
      if (!is.null(.ssi_counts_union_mismatch(own, kids_union))) {
        next
      }
      # Withholding a stratum would drag the group's printed, non-empty
      # remainder along with it (the cascade's first step never lets a stratum
      # stand withheld while that remainder prints), so a stratum loses its own
      # counts plus the remainder's, while the remainder alone loses only its
      # own. Ranking each child by what withholding it loses makes the descent
      # take the remainder before any stratum, the remainder alone being fewer
      # counts than any stratum with it. A group with no printed remainder is
      # unaffected.
      kid_kind <- cell_kind[printed_kids]
      rem_kid <- printed_kids[kid_kind == "remainder"]
      rem_total <- if (length(rem_kid) == 1L) sum(cell_counts[[rem_kid]]) else 0
      totals <- vapply(seq_along(printed_kids), function(i) {
        own_total <- sum(cell_counts[[printed_kids[[i]]]])
        if (identical(kid_kind[[i]], "stratum")) own_total + rem_total else own_total
      }, numeric(1L))
      ord <- order(totals, cell_order[printed_kids])
      taken <- c(taken, printed_kids[[ord[[1L]]]])
    }
    taken <- unique(taken)
    if (length(taken) > 0L) {
      status[taken] <- "withheld"
      next
    }
    # No printed child states a withheld cell. Each total is then tested on its
    # own against its own withheld cells, and the leaked printed cell whose
    # withheld contribution is fewest among those that meet the minimum, or the
    # fewest contribution where none does, is withheld, one per pass.
    fam_of <- vapply(withheld_rows, family_of, character(1L))
    families <- unique(fam_of[!is.na(fam_of)])
    take <- NA_character_
    take_size <- Inf
    for (family in families) {
      # Only a printed total can be stated by a printed cell beneath it, so only a
      # printed family asks for more withholding. A withheld cell under an
      # already-withheld group is hidden by that group's own withholding, not here,
      # and withholding for a total nobody prints recovers nothing and can strip an
      # open cell the group's suppression already hid.
      if (!identical(status[[family]], "printed")) {
        next
      }
      fam_cells <- withheld_rows[which(fam_of == family)]
      # What the printed total gives back is each withheld cell of the family less
      # the cells it still shows: a group that prints one stratum is counted by its
      # withheld remainder, not whole, so a below-minimum remainder is not declared
      # open by the stratum the group is showing.
      hidden_counts <- lapply(fam_cells, hidden_contribution)
      fam_union <- ssi_union_of_counts(hidden_counts)
      fam_before <- sum(vapply(fam_cells, function(cell) {
        cell_before[[cell]] - sum(cell_before[printed_descendant_rows(cell)])
      }, numeric(1L)))
      if (identical(ssi_cell_class(fam_union, before = fam_before),
                    "open")) {
        next
      }
      # The printed cells that leak this family's hidden set: the descendants that
      # the family's withheld cells still show, and the family's printed children,
      # from which a withheld leaf is recovered by subtraction. A depth is never
      # among them: `children` holds none, the depths ride the overall block, and
      # each depth always equals the overall block.
      leaked <- unique(c(
        unlist(lapply(fam_cells, printed_descendant_rows), use.names = FALSE),
        children_leaked(family)))
      if (length(leaked) == 0L) {
        next
      }
      pick <- ssi_pick_to_meet(
        fam_union, leaked, ssi_tie_key(leaked, cell_kind, cell_parent, cell_order),
        lapply(leaked, hidden_contribution))
      pick_size <- sum(hidden_contribution(pick))
      if (pick_size < take_size) {
        take <- pick
        take_size <- pick_size
      }
    }
    if (is.na(take)) {
      break
    }
    status[[take]] <- "withheld"
    # A group the cascade withholds no longer prints, so the open strata its strata
    # step joined to close that group's total are no longer stated by any printed
    # figure: release them and let the cascade decide each through the hidden set,
    # which leaves those no printed total needs to print in their own right (§13.10.4).
    # The group's below-minimum strata and its remainder are not in the map and
    # stay withheld: the release step prints only the open strata the strata step
    # joined, never a remainder, so releasing a stratum cannot print its group's
    # remainder back. A group withheld from the start never ran the strata step, so
    # it holds no entry and releases no open strata of its own. Each group is
    # released once.
    if (identical(cell_kind[[take]], "group") && take %in% names(step_withheld)) {
      status[step_withheld[[take]]] <- "printed"
      step_withheld[[take]] <- NULL
    }
  }

  ssi_result(cell_rows, cell_kind, cell_parent, cell_order, status, is_pool,
             cell_class)
}

#' The decision's result frame over the cells and their final statuses: the
#' remainder's footnote shows only where the remainder prints, meets the
#' minimum, and no stratum of its group is withheld.
#' @noRd
ssi_result <- function(cell_rows, cell_kind, cell_parent, cell_order, status,
                       is_pool, cell_class) {
  children <- split(cell_rows, cell_parent)
  children <- lapply(children, unique)
  shows_footnote <- vapply(
    cell_rows,
    function(r) {
      if (!identical(cell_kind[[r]], "remainder")) {
        return(FALSE)
      }
      if (!identical(status[[r]], "printed")) {
        return(FALSE)
      }
      if (!identical(cell_class[[r]], "open")) {
        return(FALSE)
      }
      group <- cell_parent[[r]]
      strata <- children[[group]]
      strata <- strata[!is.null(strata) & cell_kind[strata] == "stratum"]
      !any(status[strata] == "withheld")
    },
    logical(1L))
  tibble::tibble(
    row = cell_rows,
    kind = cell_kind[cell_rows],
    parent = cell_parent[cell_rows],
    order = cell_order[cell_rows],
    status = unname(status[cell_rows]),
    is_pool = unname(is_pool[cell_rows]),
    shows_footnote = unname(shows_footnote))
}

#' The disclosure frame over one rate table: `cells` names every cell with its
#' `key`, `kind`, `parent`, and `order`, and `after` and `before` give the
#' cells' procedures per department after and before the exclusions as long
#' tables (`key`, `department`, `n_procedures`), each naming a pair only where
#' that department contributes. Pairs the exclusions emptied carry zero after
#' and stand as their own frame rows, since a cell emptied by the exclusions is
#' decided on what it held before them; a pair neither table names is an empty
#' cell the decision needs no row for. The frame is what
#' `decide_ssi_disclosure` reads; the caller applies its statuses.
#' @noRd
.ssi_disclosure_frame <- function(cells, after, before) {
  pairs <- dplyr::bind_rows(
    after[c("key", "department")],
    before[c("key", "department")]) |>
    dplyr::distinct()
  frame <- pairs |>
    dplyr::left_join(after, by = c("key", "department"),
                     relationship = "many-to-one") |>
    dplyr::left_join(before, by = c("key", "department"),
                     relationship = "many-to-one") |>
    dplyr::mutate(
      procedures = as.integer(dplyr::coalesce(.data$n_procedures.x, 0L)),
      procedures_before_exclusions =
        as.integer(dplyr::coalesce(.data$n_procedures.y, 0L))) |>
    dplyr::left_join(cells, by = "key") |>
    dplyr::mutate(
      .keep = "none",
      row = .data$key, kind = .data$kind, parent = .data$parent,
      order = .data$order, department = .data$department,
      procedures = .data$procedures,
      procedures_before_exclusions = .data$procedures_before_exclusions)
  # A pair only the after-exclusions table names would decide on a cell held
  # nothing before the exclusions, which cannot be: the exclusions remove
  # procedures, never add them. A frame carrying such a pair comes from a
  # caller that built the two grids over different scopes.
  if (any(frame$procedures > frame$procedures_before_exclusions)) {
    rlang::abort(
      paste0(
        "The cell `",
        frame$row[which(frame$procedures >
                          frame$procedures_before_exclusions)[[1L]]],
        "` has more procedures after the exclusions than before them."),
      class = "neoipcr_ssi_min_rows",
      .internal = TRUE)
  }
  frame
}
