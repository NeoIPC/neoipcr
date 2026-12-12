# The SSI attribution every judgment about surgical site infections rests
# on: rule 19's error predicate and the warnings 70 to 72, which read its
# verdicts on the windows, the attribution and the eligible procedure. The
# SSI form names no procedure and no site, so an SSI is attributed
# by date to the most recent surgical procedure of the patient's record, in
# any of its stays, whose follow-up window of 30 or 90 days holds it.
#
# The decisions, in the order the Protocol and the surveillance definitions
# settle them:
#
# 1. A procedure form's window runs from its own day, counted as day 1, for
#    30 days, or 90 for a deep or organ/space infection (an unrecorded type
#    included) after a procedure that recorded an implant. An unrecorded
#    implant is no implant, and a procedure without a date opens no window.
#    Only completed forms of enrolments that are not cancelled are read: a
#    not-yet-completed form and a cancelled stay neither judge nor open a
#    window, so `validate()` finds what the import's pass finds.
# 2. `held_by_form` answers rule 19's question alone: whether ANY procedure
#    form's window holds the SSI, whatever the form's codes and revisions.
#    This is the error predicate; nothing below influences it, and an SSI no
#    form holds is rule 19's error, leaving the infection out of every
#    table.
# 3. Of the forms, only one the procedure classifier `get_procedure_group()`
#    places in one of the eight groups is a surgical procedure that opens a
#    window. A form whose codes are all no surgical procedure — a percutaneous
#    drainage among them — is a needle puncture: it neither opens nor ends a
#    window and stays out of the denominator; an operation that records a
#    drain beside its codes stays surgical, and rule 69 keeps asking about
#    the drainage codes. A form the classifier places in no group — its
#    codes naming nothing it takes, one of the two held-pending codes,
#    which holds its whole procedure out of every group, or no code at all
#    — opens none; a codeless form reads as placed by none, never as a
#    puncture.
# 4. A procedure recorded as a revision ends every earlier window on its own
#    date included — the Protocol counts a procedure's own day inside its
#    window — and opens its own; a revision whose codes no group takes, or
#    which carries no code, ends them too and opens none. Punctures end
#    nothing, revision flag or not.
# 5. A procedure on the date a surveillance-end form records death — the
#    earliest such form's date, of completed forms of stays not cancelled —
#    is absent for attribution: it ends no window, voids no attribution,
#    and takes no SSI but one recorded as present at its own surgery. The
#    pair needs a surgery at its centre: only a procedure the classifier
#    places, in a group or in none — the none of a codeless form included
#    — can take it, and a needle puncture on that date cannot. The pair
#    leaves with its procedure: attributed to
#    it, yet out of the rate, and silent — the record as the Protocol
#    expects it, no warning's to ask. Any other SSI of that date, and one
#    present at a surgery of it that no placed procedure there can take,
#    goes to the most recent earlier window that holds it.
# 6. Of the windows still holding the SSI, the most recent takes it; of the
#    procedures of that one date, all hold it together and the SSI counts
#    once. An earlier window that holds it beside them is another procedure
#    the record cannot settle against the one that took it — warning 70's
#    and 71's question, asked at the SSI and answered by naming the
#    procedures.
# 7. A procedure whose codes no group takes, or a procedure carrying no
#    code, dated on or after the most recent holder and not on the date of
#    death, voids the attribution within the window it would open. What is
#    left without an eligible procedure although a form holds it — voided,
#    punctured, ungrouped, or death-absent — is warning 72's: it leaves
#    only the rate, counting wherever else SSIs count, and its patient
#    record stays.
#
# `.ssi_attribution()` reads a dataset and returns one row per completed,
# dated SSI event of an enrolment that is not cancelled, in patient and
# event key order, with these columns:
#
# - `patient_key`, `enrollment_key`, `event_key`, `occurredAt`: the SSI
#   record, and `infection_type`: its depth as the SSI form records it.
# - `held_by_form`: decision 2, rule 19's predicate; `form_holder_keys`
#   names the forms whose naive window holds it, oldest holder first.
# - `holder_keys`: the surgical procedures whose windows still hold the SSI
#   after decisions 3 to 5, most recent first, its own date breaking ties
#   by the lower event key. For an SSI present at the surgery of the date of
#   death this is empty: the death-date procedure takes it outside the
#   windows.
# - `attributed_key` and `attributed_date`: the procedure that takes the
#   SSI — `holder_keys`' first entry, or the death-date procedure of
#   decision 5, whose flag `attributed_is_death_procedure` then stands — and
#   its date; `NA` where nothing takes it.
# - `same_date_keys`: the holders of the attributed date, the attributed
#   procedure among them; `other_holder_keys`: the holders of earlier dates.
# - `voided` and `voided_by_key`: decision 7, the voiding procedure the
#   first by date and key where several void.
# - `eligible`: the SSI has a procedure that took it and the attribution
#   stands; the pair of decision 5 stands attributed and ineligible.
#   Warning 72 reports a negation beside `held_by_form`, the pair left out.
#
# Where the dataset's option tier left out a column a decision reads, the
# decision that needs it cannot be made: windows stand on the implant flag
# and the infection type, classification on the main procedure code (with
# absent side-code columns as missing values, as in rules 66 to 69), endings
# on the revision flag, voiding follows classification, and the death date
# on the surveillance-end reason. The rules guard the columns and skip; this
# function only reads what is there.
.ssi_attribution <- function(x)
{
  check_neoipcr_ds(x)
  non_cancelled <- .non_cancelled_enrolment_keys(x)
  completed <- .completed_events(x)

  pro <- completed |>
    dplyr::filter(.data$event_type_key == "pro",
                  .data$enrollment_key %in% non_cancelled) |>
    dplyr::select("patient_key", "event_key",
                  "procedure_date" = "occurredAt") |>
    dplyr::left_join(
      x$surgeryData |>
        dplyr::mutate(has_form_data = TRUE) |>
        dplyr::select(dplyr::any_of(c(
          "event_key", "has_form_data", "implant", "revision_procedure",
          "procedure_description", "main_procedure_code",
          "side_procedure_code_1", "side_procedure_code_2"))),
      dplyr::join_by("event_key"))
  # A procedure event that carries no surgery form row joined nothing: it is
  # no form, and opens, ends and holds nothing.
  pro$has_form_data <- tidyr::replace_na(pro$has_form_data, FALSE)
  # An implant that was not recorded is no implant: the flag decides only
  # whether the longer window applies, and left `NA` it would void both.
  pro$implant <- if ("implant" %in% names(pro))
    tidyr::replace_na(pro$implant, FALSE) else FALSE
  pro$revision <- if ("revision_procedure" %in% names(pro))
    tidyr::replace_na(pro$revision_procedure, FALSE) else FALSE
  if ("main_procedure_code" %in% names(pro)) {
    slot <- function(name) if (name %in% names(pro)) pro[[name]] else NA_character_
    group <- as.character(get_procedure_group(
      pro$main_procedure_code, slot("side_procedure_code_1"),
      slot("side_procedure_code_2")))
    # The classifier answers `NA` exactly where all three code slots are
    # empty; nothing marks such a form a puncture, so a form that carries
    # them is placed by none like the codes that name no operation. An
    # event with no form row at all stays inert, as it is to every other
    # reading of the core.
    pro$ungrouped <- pro$has_form_data & (is.na(group) | group == "no_group")
  } else {
    # No code column to classify: no procedure can be placed, so none
    # opens a window, ends one, or voids an attribution.
    group <- rep(NA_character_, nrow(pro))
    pro$ungrouped <- rep(FALSE, nrow(pro))
  }
  pro$surgical <- group %in% .procedure_group_levels

  death_forms <- NULL
  if ("reason" %in% names(x$surveillanceEndData))
    death_forms <- completed |>
      dplyr::filter(.data$event_type_key == "end", !is.na(.data$occurredAt),
                    .data$enrollment_key %in% non_cancelled) |>
      dplyr::inner_join(
        x$surveillanceEndData |>
          dplyr::filter(.data$reason == "2") |>
          dplyr::select("event_key"),
        dplyr::join_by("event_key")) |>
      dplyr::select("patient_key", "death_date" = "occurredAt") |>
      dplyr::distinct()
  deaths <- if (!is.null(death_forms) && nrow(death_forms) > 0L)
    death_forms |>
      dplyr::group_by(.data$patient_key) |>
      dplyr::summarise(death_date = min(.data$death_date), .groups = "drop")
    else
      dplyr::tibble(patient_key = integer(0), death_date = as.Date(character(0)))
  pro <- pro |>
    dplyr::left_join(deaths, dplyr::join_by("patient_key"))
  pro$on_death_date <- !is.na(pro$procedure_date) & !is.na(pro$death_date) &
    pro$procedure_date == pro$death_date
  pro$death_date <- NULL

  ssi <- completed |>
    dplyr::filter(.data$event_type_key == "ssi", !is.na(.data$occurredAt),
                  .data$enrollment_key %in% non_cancelled) |>
    dplyr::select("patient_key", "enrollment_key", "event_key", "occurredAt") |>
    dplyr::inner_join(
      x$ssiData |> dplyr::select(dplyr::any_of(c(
        "event_key", "infection_type", "infection_present"))),
      dplyr::join_by("event_key"))
  ssi$infection_present <- if ("infection_present" %in% names(ssi))
    tidyr::replace_na(ssi$infection_present, FALSE) else FALSE

  if (nrow(ssi) == 0L) {
    return(.attribution_empty())
  }

  rows <- lapply(seq_len(nrow(ssi)), function(i)
    .attribute_one(
      ssi[i, ],
      pro[pro$patient_key == ssi$patient_key[[i]], ],
      deaths$death_date[match(ssi$patient_key[[i]], deaths$patient_key)]))
  out <- dplyr::bind_rows(!!!rows)
  out$patient_key <- as.integer(out$patient_key)
  out$enrollment_key <- as.integer(out$enrollment_key)
  out$event_key <- as.integer(out$event_key)
  out[order(out$patient_key, out$event_key), , drop = FALSE]
}

# The window length of one procedure for one SSI: 90 days where an implant
# was inserted and the infection is no superficial one — its unrecorded type
# a completeness problem, not a reason to place it outside a window it may
# well be in — and 30 days else.
.attribution_window <- function(implant, infection_type)
  if (implant && (is.na(infection_type) ||
                  as.character(infection_type) != "1")) 90L else 30L

.attribute_one <- function(ssi, pro, death_date) {
  date <- ssi$occurredAt[[1]]
  window <- vapply(seq_len(nrow(pro)), function(j)
    .attribution_window(pro$implant[[j]], ssi$infection_type[[1]]), integer(1))
  offset <- as.integer(date - pro$procedure_date)
  # The naive containment rule 19 asks of every form, codes, revisions and
  # death dates aside; a procedure without a date covers nothing, and an
  # event carrying no surgery form row is no form to cover with.
  naive <- pro$has_form_data & !is.na(offset) & offset >= 0L & offset < window
  # The forms whose naive window holds it, oldest date first, the lower event
  # key first among one date's — the order rule 72 lists them in.
  naive_idx <- which(naive)[order(pro$procedure_date[which(naive)],
                                   pro$event_key[which(naive)])]
  present <- isTRUE(ssi$infection_present[[1]]) &&
    !is.na(death_date) && date == death_date
  deaths_here <- which((pro$surgical | pro$ungrouped) & pro$on_death_date)
  # Decision 5: the SSI present at the surgery of the date of death leaves
  # with a procedure of that date the classifier places; a puncture there
  # takes nothing, and nothing else stands or falls here.
  takes_pair <- present && length(deaths_here) > 0L
  openers <- which(pro$surgical & !is.na(pro$procedure_date) &
                     !pro$on_death_date)
  # Decisions 3 and 4: the endings. A revision ends every earlier window on
  # its own date included; only procedures that are something to the
  # attribution — of a group or placed by none — end one, and none does on
  # the date of death.
  enders <- which((pro$surgical | pro$ungrouped) & pro$revision &
                    !is.na(pro$procedure_date) & !pro$on_death_date)
  holders <- integer(0)
  if (!takes_pair && length(openers) > 0L) {
    keep <- vapply(openers, function(j) {
      if (!naive[[j]]) return(FALSE)
      # Both masks stand over the whole vector of enders, so the later one
      # and the window-ending test align position for position.
      later <- pro$procedure_date[enders] > pro$procedure_date[[j]]
      !any(later & (date > pro$procedure_date[enders]))
    }, logical(1))
    holders <- openers[keep]
    # Most recent first, the lower event key first among one date's.
    holders <- holders[order(-as.integer(pro$procedure_date[holders]),
                             pro$event_key[holders])]
  }

  attributed_key <- NA_integer_
  attributed_date <- as.Date(NA)
  death_taken <- FALSE
  same_date <- integer(0)
  other_holders <- integer(0)
  voided <- FALSE
  voided_by <- NA_integer_
  if (takes_pair) {
    # The death-date procedures all stand on one date; the finding names
    # the one with the lower key. The pair carries all the placed procedures of
    # that date as its same-date set, so the rate places its present-at-surgery
    # count by the same shared levels an eligible SSI follows, not only overall.
    attributed_key <- min(pro$event_key[deaths_here])
    attributed_date <- date
    same_date <- sort(pro$event_key[deaths_here])
    death_taken <- TRUE
  } else if (length(holders) > 0L) {
    first <- holders[[1]]
    attributed_key <- pro$event_key[[first]]
    attributed_date <- pro$procedure_date[[first]]
    same <- holders[vapply(holders, function(j)
      pro$procedure_date[[j]] == attributed_date, logical(1))]
    # Findings name the procedures of the attributed date and of earlier
    # dates alike by key, not by the holder order.
    same_date <- sort(pro$event_key[same])
    other_holders <- sort(pro$event_key[setdiff(holders, same)])
    voiders <- which(pro$ungrouped & !is.na(pro$procedure_date) &
                       !pro$on_death_date &
                       pro$procedure_date >= attributed_date)
    if (length(voiders) > 0L) {
      reach <- vapply(voiders, function(j)
        date >= pro$procedure_date[[j]] &&
          as.integer(date - pro$procedure_date[[j]]) <
            .attribution_window(pro$implant[[j]], ssi$infection_type[[1]]),
        logical(1))
      voiders <- voiders[reach]
      if (length(voiders) > 0L) {
        voided <- TRUE
        voided_by <- pro$event_key[[voiders[[
          order(pro$procedure_date[voiders], pro$event_key[voiders])[[1]]]]]]
      }
    }
  }
  eligible <- !is.na(attributed_key) && !voided && !death_taken
  tibble::tibble(
    patient_key = ssi$patient_key[[1]],
    enrollment_key = ssi$enrollment_key[[1]],
    event_key = ssi$event_key[[1]],
    occurredAt = date,
    infection_type = ssi$infection_type[[1]],
    held_by_form = any(naive),
    form_holder_keys = list(pro$event_key[naive_idx]),
    holder_keys = list(pro$event_key[holders]),
    attributed_key = attributed_key,
    attributed_date = attributed_date,
    same_date_keys = list(same_date),
    other_holder_keys = list(other_holders),
    voided = voided,
    voided_by_key = voided_by,
    eligible = eligible,
    attributed_is_death_procedure = death_taken
  )
}

# The core's shape for a dataset without a single judgeable SSI.
.attribution_empty <- function() {
  tibble::tibble(
    patient_key = integer(0),
    enrollment_key = integer(0),
    event_key = integer(0),
    occurredAt = as.Date(character(0)),
    infection_type = factor(character(0), levels = c("1", "2", "3")),
    held_by_form = logical(0),
    form_holder_keys = list(),
    holder_keys = list(),
    attributed_key = integer(0),
    attributed_date = as.Date(character(0)),
    same_date_keys = list(),
    other_holder_keys = list(),
    voided = logical(0),
    voided_by_key = integer(0),
    eligible = logical(0),
    attributed_is_death_procedure = logical(0)
  )
}

# The stored SSI attribution slot: the wide read's attribution of every
# completed, dated SSI the dataset's kept procedures take, the SSIs recorded
# on a stay outside the period among them. The import's wide read attributes
# over every stay of the patient records it fetched, so an SSI whose own form
# stands on a readmission the period dropped still names the procedure it
# falls to, exactly as it would were the whole record in view; storing that
# attribution as a dataset member lets every SSI figure count the SSI with
# its attributed procedure even though the form itself left the dataset with
# its stay (§13.10.1).
#
# `.ssi_attribution_slot()` takes the wide copy, the attribution the wide
# read yields, the period's events as the pass judged them, and the dataset
# as the pass leaves it, and returns the slot. Beside the attribution's own
# columns it attaches the SSI form's fields the figures read (`infection_type`
# is already in the attribution; the three `organisms_*` depths,
# `infection_present`, and `sec_bsi` join from the SSI form), the named-
# infectious-agent flags, the codes of the findings, and the slot side each
# code stood in — all a carried SSI would otherwise lose with its findings —
# the wide verdicts of the rules that judge the form (rules 19 and 49 from
# the wide pass findings, rule 61 from its own wide run), and the
# `from_other_period` flag, which stands where the form's own event is no
# event of the period. A row stands where the dataset keeps the procedure it
# is attributed to and its patient, and where its own form either stands in
# the dataset or came from another period: a form the pass removed with its
# record leaves the slot with it, and the dataset then attributes it as it
# never was.
.ssi_attribution_slot <- function(wide, attribution, period_event_keys,
                                  final, v_wide, v_61) {
  named <- .findings_naming_infectious_agent(wide$infectiousAgentFindings)
  own_agent_keys <- named$event_key[named$secondary_bsi %in% FALSE]
  sec_agent_keys <- named$event_key[named$secondary_bsi %in% TRUE]
  flagged <- dplyr::bind_rows(
    v_wide[v_wide$rule_id %in% c(19L, 49L), c("event_key", "rule_id")],
    v_61[v_61$rule_id == 61L, c("event_key", "rule_id")]) |>
    dplyr::distinct()

  ssi_items <- intersect(
    c("infection_present", "sec_bsi", "organisms_superf", "organisms_deep",
      "organisms_organ"),
    names(wide$ssiData))

  rows <- attribution |>
    dplyr::left_join(
      wide$ssiData |>
        dplyr::select(dplyr::all_of(c("event_key", ssi_items))),
      dplyr::join_by("event_key")) |>
    dplyr::mutate(
      named_agent = .data$event_key %in% named$event_key,
      named_own_agent = .data$event_key %in% own_agent_keys,
      named_sec_agent = .data$event_key %in% sec_agent_keys,
      from_other_period = !(.data$event_key %in% period_event_keys))
  rows$flagged_rule_ids <- lapply(
    lapply(as.character(rows$event_key), function(key)
      flagged$rule_id[as.character(flagged$event_key) == key]),
    as.integer)

  # The codes of the form's findings and the slot side each stood in, per
  # row in the findings' own order: the per-agent readers fold a carried
  # SSI's findings back in through these (`.ssi_carried_findings()`).
  rows$named_agent_keys <- lapply(rows$event_key, function(key)
    as.integer(named$pathogen_key[named$event_key == key]))
  rows$named_agent_secondary <- lapply(rows$event_key, function(key)
    as.logical(named$secondary_bsi[named$event_key == key]))

  rows <- rows |>
    dplyr::filter(
      .data$attributed_key %in% final$events$event_key,
      .data$patient_key %in% final$patients$patient_key,
      .data$from_other_period |
        .data$event_key %in% final$events$event_key)

  finalize_to_schema(
    dplyr::select(rows, -"enrollment_key"), ssiAttribution_cols,
    final$metadata$dataset_options)
}

# The unflagged rows of a dataset's stored SSI attribution, or `NULL` where
# the dataset stores none — its member absent, or 0×0 because no validation
# pass wrote one. A flagged row stands only for a carried SSI: the pass
# removes an in-period SSI it flags with rules 19 or 49 along with the
# infection, removes the patient rule 61 flags, and an exempted form emits
# no finding to flag at all, so only a record of an earlier stay can keep a
# flagged row. Like every flagged infection it counts nowhere, so the
# readers below never see it.
.ssi_attrib_rows <- function(x) {
  slot <- x$ssiAttribution
  if (is.null(slot) || ncol(slot) == 0L)
    return(NULL)
  slot[vapply(slot$flagged_rule_ids, length, integer(1)) == 0L, ]
}

# The attribution the SSI figures read: the stored slot's rows where the
# dataset carries one, the attribution re-computed over what it holds else.
# NEOIPC-PERMANENT(dataset-format): a persisted dataset from before the slot
# carries no member and is attributed as it always was; the slot outlives
# every deployment because the rows it stores stand on stays no later read
# fetches.
.ssi_attribution_source <- function(x) {
  rows <- .ssi_attrib_rows(x)
  if (is.null(rows)) .ssi_attribution(x) else rows
}

# The event-shaped rows of the attribution's carried SSIs — the rows whose
# own form stands on a stay the dataset does not hold, or `NULL` where the
# dataset stores no slot or none is carried. Each row is the event row of
# the procedure it is attributed to with the SSI's own key: the SSI stands
# in that procedure's stay, whose legs, department, and enrolment every
# figure groups it by. `event_type_key` reads SSI; `sec_bsi` is the form's
# own answer; and the three `named_*` flags are appended, since the findings
# a real event of this kind would carry left with its stay. Rows whose
# attributed procedure the dataset no longer holds drop — with nothing to
# stand on they count nowhere.
.ssi_carry_events <- function(x) {
  rows <- .ssi_attrib_rows(x)
  if (is.null(rows))
    return(NULL)
  carry <- rows[rows$from_other_period, ]
  if (!nrow(carry))
    return(tibble::tibble())
  attributed <- x$events[match(carry$attributed_key, x$events$event_key), ]
  found <- !is.na(attributed$event_key)
  carry <- carry[found, ]
  attributed <- attributed[found, ]
  if (!nrow(carry))
    return(tibble::tibble())
  attributed$event_key <- carry$event_key
  attributed$event_type_key <-
    factor("ssi", levels = levels(x$events$event_type_key))
  attributed$sec_bsi <- as.character(carry$sec_bsi)
  attributed$named_agent <- carry$named_agent
  attributed$named_own_agent <- carry$named_own_agent
  attributed$named_sec_agent <- carry$named_sec_agent
  attributed
}

# The findings of the attribution's carried SSIs, shaped like rows of
# `infectiousAgentFindings`: one row per stored code, under the SSI's own
# event key and with the slot side the code stood in. Only the codes and
# their sides were stored; what the findings' susceptibility testing showed
# left with the form and stands nowhere, so a reader folds in a carried
# finding as one without results — as it reads an in-period finding whose
# culture returned none. Rows whose attributed procedure the dataset no
# longer hold are left in: they join to no event-shaped row and count
# nowhere, as the events of `.ssi_carry_events()` drop them.
.ssi_carried_findings <- function(x) {
  rows <- .ssi_attrib_rows(x)
  if (is.null(rows))
    return(NULL)
  carry <- rows[rows$from_other_period, ]
  if (!nrow(carry))
    return(tibble::tibble())
  tibble::tibble(
    event_key = rep(carry$event_key, lengths(carry$named_agent_keys)),
    pathogen_key = unlist(carry$named_agent_keys, use.names = FALSE),
    secondary_bsi = unlist(carry$named_agent_secondary, use.names = FALSE))
}
