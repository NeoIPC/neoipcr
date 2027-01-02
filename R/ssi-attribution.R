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
#    left without an eligible procedure although a form holds it — an
#    attribution voided, codes no group takes, a window closed by a
#    revision, a procedure on the date of death, or nothing but punctures —
#    is warning 72's: it leaves only the rate, counting wherever else SSIs
#    count, and its patient record stays.
#
# `.ssi_attribution()` reads a dataset and returns one row per completed,
# dated SSI event of an enrolment that is not cancelled, in patient and
# event key order, with these columns:
#
# - `patient_key`, `enrollment_key`, `event_key`, `occurredAt`: the SSI
#   record, and `infection_type`: its depth as the SSI form records it.
# - `held_by_form`: rule 19's predicate; `form_holder_keys`
#   names the forms whose naive window holds it, oldest holder first.
# - `holder_keys`: the surgical procedures whose windows still hold the SSI
#   once the window is set by the implant flag, ended by any revision, and
#   cleared of a procedure on the date of death, most recent first, its own
#   date breaking ties
#   by the lower event key. For an SSI present at the surgery of the date of
#   death this is empty: the death-date procedure takes it outside the
#   windows.
# - `attributed_key` and `attributed_date`: the procedure that takes the
#   SSI — `holder_keys`' first entry, or the procedure on the date of
#   death, whose flag `attributed_is_death_procedure` then stands — and
#   its date; `NA` where nothing takes it.
# - `same_date_keys`: the procedures placed on the attributed date, the
#   attributed procedure among them. Where its windows take the SSI these are
#   its same-date holders; for the date-of-death pair they are the procedures on
#   the date of death, though `holder_keys` is empty there.
#   `other_holder_keys`: the holders of earlier dates, empty for the pair.
# - `voided` and `voided_by_key`: whether a later procedure voids the
#   attribution, and `voided_by_key` the first by date and key where several void.
# - `eligible`: the SSI has a procedure that took it and the attribution
#   stands; the date-of-death pair stands attributed and ineligible.
#   Warning 72 reports a negation beside `held_by_form`, the pair left out.
# - `reason` and `reason_key`: on the row warning 72 reports — held,
#   without an eligible procedure, not the death-date pair — the reason the
#   infection stands without one, and `reason_key` the form that reason is
#   about: 1 `voided` (decision 7 undid the attribution; of the voiders,
#   the most recent), 2 `ungrouped` (a holding form off the date of death
#   that no later revision ends carries codes no group takes, or none; of
#   these, the most recent), 3 `revision_closed_window` (a revision ended
#   the window of every operation form holding the infection; the most
#   recent revision that ended the most recent of those forms),
#   4 `procedure_on_death_date` (a placed form on the date of death holds
#   the infection, which is not recorded present at its surgery; the
#   lowest key of those forms), and 5 `puncture` (every holding form is
#   one; of these the most recent, a puncture off the date of death
#   before one on it). Of the five the lowest number that holds names the
#   row: the reason says what to look at first, and a
#   repair of its form can bring the finding back under another reason,
#   among them a second form on one date answering the same reason, which
#   the repair of the named form leaves standing. Every other row carries
#   `NA`.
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
  voider_idx <- integer(0)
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
        voider_idx <- voiders
        voided_by <- pro$event_key[[voiders[[
          order(pro$procedure_date[voiders], pro$event_key[voiders])[[1]]]]]]
      }
    }
  }
  eligible <- !is.na(attributed_key) && !voided && !death_taken
  # Warning 72's reason and the form it is about: of the five branches
  # below, the first that holds names the row — the order answers a
  # reader who can repair the record with what to look at first; a repair
  # can bring the finding back under another reason, a second same-date
  # form answering the same reason among them.
  # A held form is a puncture, a form no group takes, or a surgery; a
  # held surgery off the
  # date of death that no revision ended would have taken the SSI through
  # the holder test above, so a held form that stands unclosed is always
  # one no group takes.
  reason <- NA_character_
  reason_key <- NA_integer_
  if (!eligible && !death_taken && length(naive_idx) > 0L) {
    if (voided) {
      # Of the voiders the most recent: repaired, it takes the infection
      # itself, while a repaired earlier one would stand voided by it.
      reason <- "voided"
      reason_key <- pro$event_key[[voider_idx[[order(
        -as.integer(pro$procedure_date[voider_idx]),
        pro$event_key[voider_idx])[[1]]]]]]
    } else {
      held_ops <- naive_idx[(pro$surgical[naive_idx] |
                                pro$ungrouped[naive_idx]) &
                              !pro$on_death_date[naive_idx]]
      open_ops <- held_ops[!vapply(held_ops, function(j)
        any(pro$procedure_date[enders] > pro$procedure_date[[j]] &
              date > pro$procedure_date[enders]), logical(1))]
      open_ungrouped <- open_ops[pro$ungrouped[open_ops]]
      if (length(open_ungrouped) > 0L) {
        # Codes entered here let this very form take the infection; of
        # these the most recent, since a repaired earlier one would stand
        # voided by this form still carrying no group's codes.
        reason <- "ungrouped"
        reason_key <- pro$event_key[[open_ungrouped[[order(
          -as.integer(pro$procedure_date[open_ungrouped]),
          pro$event_key[open_ungrouped])[[1]]]]]]
      } else if (length(held_ops) > 0L) {
        # Every operation form holding the infection stands ended, and
        # the most recent of them an ender: an unended surgical one would
        # have taken the SSI, an unended ungrouped one answers under
        # `ungrouped`. The ender named holds the infection in its own
        # window no longer: holding it, it stood unended, for a later
        # ender of it would end this window too and stand the more recent
        # ender here — and an unended witness is surgical, so would have
        # taken the SSI, or answers under `ungrouped`.
        victim <- held_ops[[order(
          -as.integer(pro$procedure_date[held_ops]),
          pro$event_key[held_ops])[[1]]]]
        closers <- enders[pro$procedure_date[enders] >
                            pro$procedure_date[[victim]] &
                          date > pro$procedure_date[enders]]
        reason <- "revision_closed_window"
        reason_key <- pro$event_key[[closers[[order(
          -as.integer(pro$procedure_date[closers]),
          pro$event_key[closers])[[1]]]]]]
      } else {
        death_placed <- naive_idx[(pro$surgical[naive_idx] |
                                      pro$ungrouped[naive_idx]) &
                                    pro$on_death_date[naive_idx]]
        if (length(death_placed) > 0L) {
          reason <- "procedure_on_death_date"
          reason_key <- min(pro$event_key[death_placed])
        } else {
          # Of the holding punctures the most recent, one off the date of
          # death before one on it: entering an operation on the named
          # form's date is what clears the finding, and the repair to look
          # at is not the surgery of the death.
          reason <- "puncture"
          reason_key <- pro$event_key[[naive_idx[[order(
            pro$on_death_date[naive_idx],
            -as.integer(pro$procedure_date[naive_idx]),
            pro$event_key[naive_idx])[[1]]]]]]
        }
      }
    }
  }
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
    attributed_is_death_procedure = death_taken,
    reason = reason,
    reason_key = reason_key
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
    attributed_is_death_procedure = logical(0),
    reason = character(0),
    reason_key = integer(0)
  )
}

# The SSI slot's flagged rules: the wide findings, the SSI-form error rules of the
# full validation `v_ssi`, and the carry gate's findings on carried forms,
# deduplicated. `v_ssi` is filtered to the SSI-form error rules because its other
# findings flagged the patient and removed the record entirely, so only the form's
# own rules belong on a surviving row. The wide findings and the carry flags need no
# such filter: the slot keys flags onto its rows by `event_key`, so a finding on any
# other event — rule 49 walks a patient's infections, so it reaches non-SSI keys
# too — matches no row and drops out.
.ssi_slot_flags <- function(wide_ssi_flags, v_ssi, carry_flags) {
  dplyr::bind_rows(
    wide_ssi_flags[, c("event_key", "rule_id")],
    v_ssi[v_ssi$rule_id %in% .ssi_attribution_error_rules,
           c("event_key", "rule_id")],
    carry_flags) |>
    dplyr::distinct()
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
# read yields, the period's events as the pass judged them, the dataset as the
# pass leaves it, the event keys the carried stays' pass kept
# (`carry_surviving`, `.ssi_carry_survival()`), the flags that pass raises on the
# carried forms (`carry_flags`), and the event keys the same per-stay pass kept
# for the outside procedures an in-period SSI is attributed to
# (`outside_attrib_surviving`), and returns the slot. Beside the
# attribution's own columns it attaches the SSI form's fields the figures read
# (`infection_type` is already in the attribution; the three `organisms_*`
# depths, `infection_present`, and `sec_bsi` join from the SSI form), the named-
# infectious-agent flags, the codes of the findings, and the slot side each
# code stood in — all a carried SSI would otherwise lose with its findings —
# the verdicts of the rules that judge the form (rules 19 and 49 from the wide
# pass findings, the SSI forms' error rules 20, 41, 42, 55, and 61 from their own
# wide run, and the carried form's own narrow-rule findings from `carry_flags`),
# and the `from_other_period` flag, which stands where the form's own event is
# no event of the period. A row stands where the dataset keeps the procedure it
# is attributed to and its patient, and where its own form either stands in the
# dataset or came from another period whose stay survived the pass: a form the
# pass removed with its record, and a carried SSI on a stay that same pass or
# the orphan removal would take, leave the slot with them, and the dataset then
# attributes what remains as it never was. The `attributed_outside_period` flag
# stands on the remaining
# case, an in-period form the wide read attributed to a procedure of another
# period: the row stays with that stored verdict so the own period's event-
# based readers leave its event out (§13.1.5), even though the period holds
# neither the procedure nor a stay to group it by.
.ssi_attribution_slot <- function(wide, attribution, period_event_keys,
                                  final, wide_ssi_flags, v_ssi, carry_surviving,
                                  carry_flags, outside_attrib_surviving) {
  named <- .findings_naming_infectious_agent(wide$infectiousAgentFindings)
  own_agent_keys <- named$event_key[named$secondary_bsi %in% FALSE]
  sec_agent_keys <- named$event_key[named$secondary_bsi %in% TRUE]
  flagged <- .ssi_slot_flags(wide_ssi_flags, v_ssi, carry_flags)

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

  # An in-period SSI the wide read attributed to a procedure of another period
  # counts with that procedure, not with its own stay (§13.1.5). The importing
  # period's event-based readers must leave its own event out, so the row stays
  # and carries the verdict; the period holding the procedure counts it as a
  # carried row. `period_event_keys` is the window's own events, so a procedure
  # the pass removed but the window held is not outside — that SSI has no
  # eligible procedure and counts with its own stay, as the absent key leaves
  # the flag false. The flag stands only where the attributed procedure's stay
  # survives the pass a carried stay answers for (`outside_attrib_surviving`,
  # `.ssi_carry_survival()`): attribution to a procedure that would not stand as
  # a stay of the period is no reason to leave the SSI out, so it counts with its
  # own stay, the mirror of a carried SSI on an ineligible stay.
  rows$attributed_outside_period <-
    !rows$from_other_period &
    !is.na(rows$attributed_key) &
    !(rows$attributed_key %in% period_event_keys) &
    rows$attributed_key %in% outside_attrib_surviving

  rows <- rows |>
    dplyr::filter(
      .data$attributed_key %in% final$events$event_key |
        .data$attributed_outside_period,
      .data$patient_key %in% final$patients$patient_key,
      # An in-period form stands where the dataset keeps its event. A carried
      # one stands only where its stay survived the pass that judges a carried
      # stay (`.ssi_carry_survival()`): a stay the pass or the orphan removal
      # takes — an ineligible admission past the day-of-life window, for one —
      # leaves its SSI with it, exactly as an in-period form the pass removes
      # leaves the slot with its record.
      .data$event_key %in% final$events$event_key |
        (.data$from_other_period & .data$event_key %in% carry_surviving))

  # The wide read's shared verdict and the patient's earliest death date, frozen so
  # a narrowed read cannot re-derive them differently (§13.10.1). Both are the wide
  # ones: computed over `wide`, where every same-date candidate and every death
  # form the import saw still stands, not over the dataset the period left. The
  # death date is a patient fact stored on each row; a patient with no SSI row is
  # the boundary named in the slot's schema comment.
  wide_cells <- .surgery_procedure_cells(wide)
  shared <- .ssi_shared_levels(
    attribution,
    stats::setNames(as.character(wide_cells$pro_cat), wide_cells$event_key),
    stats::setNames(as.character(wide_cells$pro_stratum), wide_cells$event_key))
  rows <- rows |>
    dplyr::left_join(shared, by = "event_key") |>
    dplyr::left_join(.patient_earliest_death_dates(wide), by = "patient_key") |>
    dplyr::rename(patient_death_date = "death_date")

  # `reason` and `reason_key` answer warning 72's finding, not the stored
  # verdict: the slot's schema declares neither, and `finalize_to_schema()`
  # refuses a column it does not.
  finalize_to_schema(
    dplyr::select(rows, -"enrollment_key", -"reason", -"reason_key"),
    ssiAttribution_cols,
    final$metadata$dataset_options)
}

# The unflagged rows of a dataset's stored SSI attribution, or `NULL` where
# the dataset stores none — its member absent, or 0×0 because no validation
# pass wrote one. A flagged row stands only for a carried SSI. An in-period SSI
# that a rule flags is gone with the record that rule removes: rules 19 and 49
# take the infection, every other error rule — the SSI forms' rules 20, 41, 42,
# 55, and 61 among them — takes the patient, and the slot builder keeps a row
# only where the dataset keeps its patient. Only a form on a stay outside the
# period escapes the narrow pass, so only a carried row can keep a flag: the
# carried stays' gate judges a carried form's own narrow errors and folds them
# in as flags rather than removals, so a carried form a rule flags stays in the
# slot flagged where its survival holds and never enters a count. Like every
# flagged infection it counts nowhere, so the readers below never see it.
.ssi_attrib_rows <- function(x) {
  slot <- x$ssiAttribution
  if (is.null(slot) || ncol(slot) == 0L)
    return(NULL)
  slot[vapply(slot$flagged_rule_ids, length, integer(1)) == 0L, ]
}

# The own event keys of the stored attribution's unflagged rows that the wide
# read attributed to a procedure of another period, or `integer(0)` where the
# dataset stores none. An in-period SSI whose form stands in the dataset but
# which the wide read attributed to a procedure the period's window does not
# hold counts with that procedure's stay, not its own (§13.1.5), so the
# importing period's event-based readers leave its own event out; the period
# holding the procedure counts it as a carried row, and the two consecutive
# period imports together count it once. A dataset the pass did not run stores
# no rows, and one stored without a slot stores none at all; both give none.
.ssi_attributed_outside_keys <- function(x) {
  slot <- x$ssiAttribution
  if (is.null(slot) || ncol(slot) == 0L)
    return(integer(0))
  as.integer(
    slot$event_key[
      vapply(slot$flagged_rule_ids, length, integer(1)) == 0L &
        slot$attributed_outside_period])
}

# The attribution the SSI figures read: the stored slot's rows where the
# dataset carries one, the attribution re-computed over what it holds else.
# NEOIPC-PERMANENT(dataset-format): a persisted dataset from before the slot
# carries no member and is attributed as it always was; the slot outlives
# every deployment because the rows it stores stand on stays no later read
# fetches. Where the dataset narrows after the slot was written and drops an SSI's
# attributed procedure, the stored rows leave that SSI out of the rate with the
# procedure, while the recompute re-attributes it to a surviving one; freezing the
# import's attribution is what the stored path buys with that asymmetry (§13.10.1).
.ssi_attribution_source <- function(x) {
  rows <- .ssi_attrib_rows(x)
  if (is.null(rows))
    return(.ssi_attribution(x))
  # The rate and the denominator group an SSI by its attributed procedure's
  # stay (§13.10.1); an SSI the wide read attributed to a procedure of another
  # period has no such stay in this dataset, so it stands in no rate cell and
  # removes no procedure here. The period holding the procedure counts it as a
  # carried row; `period_event_keys`'s window holds the procedure there. Only
  # the event-based readers (`get_infection_counts()` and the per-infection
  # figures) would otherwise count its own event in both periods, and
  # `.ssi_attributed_outside_keys()` leaves those out. A recomputed attribution
  # sees no other period and never marks the flag.
  # The stored slot's rows carry `attributed_outside_period`; a recomputed
  # attribution returned above and marks no flag.
  if (nrow(rows))
    rows <- rows[!rows$attributed_outside_period, ]
  rows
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
