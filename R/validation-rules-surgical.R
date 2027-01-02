# Find surgical site infections that fall outside the follow-up window of
# every procedure form recorded for the patient. The protocol counts the
# procedure date as day 1 of the window, which lasts 30 days, or 90 days for
# a deep or organ/space infection after a procedure with an implant, so the
# window covers the offsets 0 to 29 (or 89) from the procedure. Procedures
# from the patient's other enrolments count, since an infection can follow a
# procedure of an earlier stay. Only completed forms of enrolments that are
# not cancelled are read: a not-yet-completed form and a cancelled stay
# neither judge nor open a window, so that `validate()` finds what the
# import's pass finds. The question of rule 19 is the attribution core's
# naive one — whether ANY procedure form holds the SSI in its window,
# whatever the form's codes and revisions — and where some form does yet no
# surgical procedure takes the infection, it is warning 72's to ask, not
# this error's to condemn.
validation_rule_19 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (!"infection_type" %in% names(x$ssiData) ||
      !"implant" %in% names(x$surgeryData))
    return(.rule_skipped(
      19L, "the infection type on the SSI form and the implant flag on the surgery form"))

  # An SSI without a date has no offset to judge: it is not outside any
  # window, so the core returns no row for it and it is left to the rules
  # about the form itself.
  .ssi_attribution(x) |>
    dplyr::filter(!.data$held_by_form) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, 19L),
      dplyr::join_by("event_key"), na_matches = "never") |>
    tidyr::nest(context = "infection_type") |>
    dplyr::mutate(
      rule_id        = 19L,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# Rules 22–24 share one shape: a procedure code on the surgery form that is
# not a syntactically valid ICHI code. Only the grammar is checked, since the
# classification itself is not bundled; the code travels under one name
# whichever of the three slots it came from.
.rule_invalid_ichi_code <- function(x, exceptions, rule_id, code_col)
{
  check_neoipcr_ds(x)
  if (!all(c("procedure_description", code_col) %in% names(x$surgeryData)))
    return(.rule_skipped(
      rule_id, sprintf("the surgery form's procedure description and %s", code_col)))
  id <- rule_id

  x$events |>
    dplyr::filter(.data$event_type_key == "pro") |>
    dplyr::select("patient_key", "enrollment_key", "event_key") |>
    dplyr::inner_join(
      x$surgeryData |>
        dplyr::select("event_key", "procedure_description",
                      "procedure_code" = tidyselect::all_of(code_col)),
      dplyr::join_by("event_key")) |>
    dplyr::filter(!is.na(.data$procedure_code) &
                  !is_valid_ichi_code(.data$procedure_code)) |>
    dplyr::anti_join(
      .rule_exceptions(exceptions, id),
      dplyr::join_by("event_key"), na_matches = "never") |>
    tidyr::nest(context = c("procedure_description", "procedure_code")) |>
    dplyr::mutate(
      rule_id        = id,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# Find surgical procedures whose main procedure code is not a valid ICHI code.
validation_rule_22 <- function(x, exceptions)
  .rule_invalid_ichi_code(x, exceptions, 22L, "main_procedure_code")

# Find surgical procedures whose first side procedure code is not a valid
# ICHI code.
validation_rule_23 <- function(x, exceptions)
  .rule_invalid_ichi_code(x, exceptions, 23L, "side_procedure_code_1")

# Find surgical procedures whose second side procedure code is not a valid
# ICHI code.
validation_rule_24 <- function(x, exceptions)
  .rule_invalid_ichi_code(x, exceptions, 24L, "side_procedure_code_2")

# --- Rules 66–69: the placement of a procedure among the groups -------------
# These four ask the partners about a procedure the group rules cannot settle
# from its codes alone, or whose recorded codes say something the form's
# other answers contradict. Each reads the whole procedure — the main code
# and both side codes — beside what it needs of the rest of the form.

.rule_procedure_code_cols <-
  c("main_procedure_code", "side_procedure_code_1", "side_procedure_code_2")

# The procedure events with their codes and any further form columns a rule
# reads, or a skip when the dataset lacks the main code or one of those
# further columns. An absent side-code column stands in as a missing value
# in every row, as in the surgical counts: a dataset from a form version
# without them is counted and asked about alike.
.rule_procedures <- function(x, rule_id, extra_cols = character()) {
  need <- c("main_procedure_code", extra_cols)
  if (!all(need %in% names(x$surgeryData)))
    return(.rule_skipped(
      rule_id,
      sprintf("the surgery form's %s",
              if (length(need) == 1L) need
              else paste(need, collapse = " and "))))
  surgeryData <- .surgery_code_columns(x$surgeryData)
  x$events |>
    dplyr::filter(.data$event_type_key == "pro") |>
    dplyr::select("patient_key", "enrollment_key", "event_key") |>
    dplyr::inner_join(
      surgeryData |>
        dplyr::select(
          tidyselect::all_of(c("event_key", .rule_procedure_code_cols,
                               extra_cols))),
      dplyr::join_by("event_key"))
}

# The codes of one procedure, main first, with the absent ones left out.
.rule_procedure_codes_of <- function(df, i) {
  codes <- vapply(.rule_procedure_code_cols,
                  \(col) df[[col]][[i]], character(1))
  codes[!is.na(codes)]
}

# Find class I procedures whose own procedure group opens a tract. A class I
# wound of such a procedure is clean-contaminated by the protocol's own
# reading, so the wound class and the codes do not agree: either the wound
# class is too low or the codes are not the operation that was done.
validation_rule_66 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  df <- .rule_procedures(x, 66L, "wound_class")
  if (is.null(df)) return(df)
  df$found <- vapply(seq_len(nrow(df)), function(i) {
    if (!identical(as.character(df$wound_class[[i]]), "1"))
      return(NA_character_)
    .rule_procedure_opening_code(df, i)
  }, character(1))
  df |>
    dplyr::filter(!is.na(.data$found)) |>
    dplyr::anti_join(.rule_exceptions(exceptions, 66L),
                     dplyr::join_by("event_key"), na_matches = "never") |>
    dplyr::rename(procedure_code = "found") |>
    tidyr::nest(context = c("wound_class", "procedure_code")) |>
    dplyr::mutate(
      rule_id = 66L,
      patient_key = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key = .data$event_key,
      context = .data$context,
      .keep = "none")
}

# The first stem of the procedure that opens a tract of the procedure's own
# group, or `NA`. Only a recorded stem has a tract; the group is the one the
# procedure's codes together take.
.rule_procedure_opening_code <- function(df, i) {
  # The group the procedure's codes together take, held pending codes
  # included: a procedure the classifier places nowhere has no own group
  # whose tract could open, and rule 68 already asks about it.
  g <- as.character(get_procedure_group(df$main_procedure_code[[i]],
                                        df$side_procedure_code_1[[i]],
                                        df$side_procedure_code_2[[i]]))
  if (is.na(g) || !(g %in% .procedure_group_levels)) return(NA_character_)
  codes <- .rule_procedure_codes_of(df, i)
  stems <- unlist(lapply(codes, .procedure_stems_of_one), use.names = FALSE)
  if (length(stems) == 0L) return(NA_character_)
  idx <- match(stems, .procedure_code_table$procedure_code)
  recorded <- !is.na(idx)
  code_group <- .procedure_group_for_stem(stems)
  tract <- rep(NA_character_, length(stems))
  tract[recorded] <- .procedure_code_table$tract[idx[recorded]]
  hits <- which(code_group == g & !is.na(tract) &
                  tract %in% .procedure_opening_tracts)
  if (length(hits) == 0L) NA_character_ else stems[[hits[[1]]]]
}

# Find procedures an approach code alone places. The codes name the road
# taken — a laparoscopy, a thoracotomy, a craniotomy — and not the operation
# done through it: the procedure rests on an incision with nothing behind
# it, which asks whether the operation itself was left out of the codes.
validation_rule_67 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  df <- .rule_procedures(x, 67L)
  if (is.null(df)) return(df)
  df$found <- vapply(seq_len(nrow(df)),
                     \(i) .rule_procedure_approach_only_code(df, i),
                     character(1))
  df |>
    dplyr::filter(!is.na(.data$found)) |>
    dplyr::anti_join(.rule_exceptions(exceptions, 67L),
                     dplyr::join_by("event_key"), na_matches = "never") |>
    dplyr::rename(procedure_code = "found") |>
    tidyr::nest(context = "procedure_code") |>
    dplyr::mutate(
      rule_id = 67L,
      patient_key = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key = .data$event_key,
      context = .data$context,
      .keep = "none")
}

# The first approach stem when approach codes and codes that are no surgical
# procedure are all the procedure holds, else `NA`.
.rule_procedure_approach_only_code <- function(df, i) {
  # A held pending code means the procedure is no approach code's alone:
  # the classifier places it in no group, and rule 68 asks about the code.
  if (.procedure_holds_procedure(df$main_procedure_code[[i]],
                                 df$side_procedure_code_1[[i]],
                                 df$side_procedure_code_2[[i]]))
    return(NA_character_)
  codes <- .rule_procedure_codes_of(df, i)
  stems <- unlist(lapply(codes, .procedure_stems_of_one), use.names = FALSE)
  if (length(stems) == 0L) return(NA_character_)
  groups <- .procedure_group_for_stem(stems)
  placed <- groups %in% .procedure_group_levels
  is_approach <- .procedure_stems_are_approach(stems)
  if (any(placed & !is_approach)) return(NA_character_)
  approach_hits <- which(placed & is_approach)
  if (length(approach_hits) == 0L) NA_character_ else stems[[approach_hits[[1]]]]
}

# Find a code no group takes, and a code whose group the partners queried.
# A valid code no rule places, or one whose query is still pending, says the
# procedure cannot be grouped from its codes; the peritoneal dialysis access
# counts as abdominal unless the procedure holds a shunt code beside it, and
# the umbilical vein repair was recorded only with an implant and is probably
# a patch closure: each queried code is asked about whenever the procedure
# itself does not settle it.
validation_rule_68 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  df <- .rule_procedures(x, 68L)
  if (is.null(df)) return(df)
  df$found <- vapply(seq_len(nrow(df)),
                     \(i) .rule_procedure_ungrouped_code(df, i),
                     character(1))
  df |>
    dplyr::filter(!is.na(.data$found)) |>
    dplyr::anti_join(.rule_exceptions(exceptions, 68L),
                     dplyr::join_by("event_key"), na_matches = "never") |>
    dplyr::rename(procedure_code = "found") |>
    tidyr::nest(context = "procedure_code") |>
    dplyr::mutate(
      rule_id = 68L,
      patient_key = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key = .data$event_key,
      context = .data$context,
      .keep = "none")
}

# The first code no group takes — a pending stem or a stem the placement
# table and the axes alike leave out — else the first queried code the
# procedure does not settle, else `NA`. A value no ICHI grammar reads is
# rules 22 to 24's to report, an error on the same form: this warning asks
# of valid codes only.
.rule_procedure_ungrouped_code <- function(df, i) {
  codes <- .rule_procedure_codes_of(df, i)
  if (length(codes) == 0L) return(NA_character_)
  stems <- unlist(lapply(codes, .procedure_stems_of_one), use.names = FALSE)
  if (length(stems) == 0L) return(NA_character_)
  ungrouped <- which(.procedure_group_for_stem(stems) == "no_group")
  if (length(ungrouped) > 0L) return(stems[[ungrouped[[1]]]])
  idx <- match(stems, .procedure_code_table$procedure_code)
  conditional_at <- which(!is.na(idx) & .procedure_code_table$conditional[idx])
  shunt <- any(stems %in% .procedure_shunt_codes)
  for (at in conditional_at) {
    # A shunt code settles the peritoneal access: beside it the code names
    # the shunt's peritoneal end. The umbilical vein repair's query is about
    # what was done, which no other code of the procedure answers.
    if (identical(stems[[at]], "KMA.FA.AA") && shunt) next
    return(stems[[at]])
  }
  NA_character_
}

# Find a procedure carrying one of the percutaneous abdominal drainages.
# Both are no surgical procedure; the warning asks what the form describes
# beside them, since an open drainage coded percutaneous belongs among the
# abdominal procedures and a percutaneous one does not belong among
# procedures at all.
validation_rule_69 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  df <- .rule_procedures(x, 69L, "procedure_description")
  if (is.null(df)) return(df)
  asked <- c("KMA.JB.AE", "PAK.JB.AE")
  df$found <- vapply(seq_len(nrow(df)), function(i) {
    stems <- unlist(lapply(.rule_procedure_codes_of(df, i),
                           .procedure_stems_of_one), use.names = FALSE)
    hits <- which(stems %in% asked)
    if (length(hits) == 0L) NA_character_ else stems[[hits[[1]]]]
  }, character(1))
  df |>
    dplyr::filter(!is.na(.data$found)) |>
    dplyr::anti_join(.rule_exceptions(exceptions, 69L),
                     dplyr::join_by("event_key"), na_matches = "never") |>
    dplyr::rename(procedure_code = "found") |>
    tidyr::nest(context = c("procedure_description", "procedure_code")) |>
    dplyr::mutate(
      rule_id = 69L,
      patient_key = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key = .data$event_key,
      context = .data$context,
      .keep = "none")
}

# The columns warnings 70 to 72 need: those the SSI attribution reads to
# decide anything beyond rule 19's naive window question, and
# `procedure_description`, by which its findings name the procedures they
# list and from which they decide nothing. The warnings ask what the
# attribution could not settle, so they guard these together: where an
# option tier left one out, all three skip and none reports what it cannot
# decide or cannot name.
.attribution_missing <- function(x) {
  setdiff(
    c("infection_type", "infection_present",
      "implant", "revision_procedure", "main_procedure_code",
      "procedure_description", "reason"),
    c(names(x$ssiData), names(x$surgeryData),
      names(x$surveillanceEndData)))
}

.attribution_skip_text <- paste(
  "the columns the SSI attribution reads to decide, and the description by",
  "which its findings name procedures: the infection type and the",
  "infection-present flag on the SSI form; the implant flag, the revision",
  "flag, the main procedure code, and the procedure description on the",
  "surgery form; and the reason on the surveillance-end form")

# Findings of the attribution: the SSI stays the finding's record, and the
# named procedures travel as context rows, each by its description and the
# first of its codes, in the order the finding's key column lists them.
# `context_extra` names a column of the finding's attribution rows to carry
# into every context row beside the procedure's description and code.
.attribution_finding <- function(a, named_keys_col, rule_id, exceptions, x,
                                 context_extra = NULL) {
  named <- .attribution_procedure_names(x)
  extra <- context_extra %||% character(0L)
  findings <- a |>
    dplyr::anti_join(.rule_exceptions(exceptions, rule_id),
                     dplyr::join_by("event_key"), na_matches = "never") |>
    dplyr::mutate(.finding_row = dplyr::row_number())
  # The context travels by the finding's row, never by `event_key`: a stay
  # recorded under no key cannot be identified by one, and joining on it
  # would let every such stay name the procedures of all of them.
  contexts <- findings |>
    dplyr::select(".finding_row",
                  procedure_key = dplyr::all_of(named_keys_col),
                  dplyr::all_of(extra)) |>
    tidyr::unchop(dplyr::all_of("procedure_key")) |>
    dplyr::left_join(named, by = c("procedure_key" = "event_key")) |>
    dplyr::select(".finding_row", "procedure_description", "procedure_code",
                  dplyr::all_of(extra)) |>
    tidyr::nest(context = dplyr::all_of(
      c("procedure_description", "procedure_code", extra)))
  findings |>
    dplyr::inner_join(contexts, dplyr::join_by(".finding_row")) |>
    dplyr::mutate(
      rule_id        = rule_id,
      patient_key    = .data$patient_key,
      enrollment_key = .data$enrollment_key,
      event_key      = .data$event_key,
      context        = .data$context,
      .keep = "none")
}

# The surgery forms as the findings name them: each form by its description
# and the first of its three codes that holds one, since the classifier
# reads all three slots together and the form does not rank them.
.attribution_procedure_names <- function(x) {
  slot <- function(name)
    if (name %in% names(x$surgeryData))
      x$surgeryData[[name]]
    else
      rep(NA_character_, nrow(x$surgeryData))
  tibble::tibble(
    event_key             = x$surgeryData$event_key,
    procedure_description = slot("procedure_description"),
    procedure_code = dplyr::coalesce(slot("main_procedure_code"),
                                     slot("side_procedure_code_1"),
                                     slot("side_procedure_code_2")))
}

# Find surgical site infections that another procedure's window holds beside
# the one the SSI is attributed to: the record cannot tell which procedure
# opened the infected site, which an organ/space infection's definition
# needs, so the warning names the other holders and removes nothing — the
# rate takes the most recent holder alone.
validation_rule_70 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (length(.attribution_missing(x)) > 0L)
    return(.rule_skipped(70L, .attribution_skip_text))
  .attribution_finding(
    .ssi_attribution(x) |>
      dplyr::filter(.data$eligible,
                    !.data$attributed_is_death_procedure,
                    lengths(.data$other_holder_keys) > 0L),
    "other_holder_keys", 70L, exceptions, x)
}

# Find surgical site infections that two or more procedures of the most
# recent date hold together: they share the infection in the record, so the
# rate counts it once, in their group's row where they share a group and
# otherwise in the overall row alone — and the warning names them all, since
# which one opened the infected site the record cannot tell.
validation_rule_71 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (length(.attribution_missing(x)) > 0L)
    return(.rule_skipped(71L, .attribution_skip_text))
  .attribution_finding(
    .ssi_attribution(x) |>
      dplyr::filter(.data$eligible,
                    !.data$attributed_is_death_procedure,
                    lengths(.data$same_date_keys) >= 2L),
    "same_date_keys", 71L, exceptions, x)
}

# Find surgical site infections no eligible procedure receives although a
# procedure form holds them in its window: rule 19's error stands down
# because some form does hold them, yet the attribution voided the one that
# took them, a revision closed the window that held them, or only a
# puncture, an unplaced code, a form without any code, or a procedure on
# the date of death stood there. The context's `reason` names which it is,
# and leads its rows with the procedure the reason is about. The SSI
# present at the surgery on the date of death leaves with its procedure, as
# the death-date handling in `R/ssi-attribution.R` gives it and the
# Protocol expects, and stays silent.
# The warning leaves the infection out of the rate alone; wherever else
# SSIs count, and in `n_infections`, it counts.
validation_rule_72 <- function(x, exceptions)
{
  check_neoipcr_ds(x)
  if (length(.attribution_missing(x)) > 0L)
    return(.rule_skipped(72L, .attribution_skip_text))
  a <- .ssi_attribution(x) |>
    dplyr::filter(.data$held_by_form, !.data$eligible,
                  !.data$attributed_is_death_procedure)
  # The core's `reason_key` names the procedure the row's `reason` is
  # about — it never stands empty on these rows, for every form that holds
  # an infection is a puncture, a form no group takes, or a surgery, and
  # each reason takes one of them or the revision that closed a window. It
  # stands among the holding forms whenever its own window holds the
  # infection; only the revision that closed a window may end one without
  # holding the infection itself, and its key is then not among
  # `form_holder_keys`. Move the named procedure to the front of the
  # holding keys, and where it is none of them carry it in front from
  # outside, so the finding's first context row is always the procedure the
  # reason names without listing it twice.
  a$named_procedure_keys <- Map(
    function(keys, lead) c(lead, keys[keys != lead]),
    a$form_holder_keys, a$reason_key)
  .attribution_finding(a, "named_procedure_keys", 72L, exceptions, x,
                       context_extra = "reason")
}
