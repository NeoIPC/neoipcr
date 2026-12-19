#' @include schema-cols-shared.R
#' @include schema-validation.R
#' @include calc-procedure-categories.R
#' @include calc-rates.R
NULL

# Schema declarations for the stored SSI attribution slot of a dataset:
#   ssiAttribution — one row per SSI the import's wide read attributed to a
#                    procedure the dataset keeps, the period's own SSIs among
#                    them. A row stands on the SSI form, not on a stay: where
#                    the form was recorded on a stay outside the period, the
#                    row stays and its `from_other_period` flag stands, so
#                    the SSI counts with the procedure it is attributed to
#                    (§13.10.1). Conversely, where the period's own SSI the
#                    wide read attributed to a procedure of another period,
#                    the row stays with its `attributed_outside_period` flag
#                    standing: the period holds neither that procedure nor a
#                    stay to group the SSI by, so it enters no rate cell here
#                    and the event-based readers leave its own event out, the
#                    period of the procedure counting it as a carried row
#                    (§13.1.5). The row carries the attribution itself —
#                    holder, windows, voiding, eligibility — the form fields
#                    the SSI figures read, the verdicts of the rules that
#                    judged the form (19 and 49 of the wide pass, its error
#                    rules 20, 41, 42, 55, and 61, and — for a carried form — the
#                    narrow pass's own errors on it), and the infectious-agent
#                    codes the form's findings named with the slot side each
#                    stood in — nothing of their susceptibility testing, so a
#                    carried finding reads as untested; a flagged row counts in
#                    no figure, and a carried row counts only where its own stay
#                    would survive the pass. Beside the attribution it stores the
#                    read's verdicts a narrowed read could otherwise re-derive
#                    differently: the shared group, stratum, and remainder of
#                    the SSI's same-date candidates, so the rate table places
#                    the SSI in the row the import chose even where a candidate
#                    stood on a stay the period dropped; and the patient's
#                    earliest death date, which the unpaired-death exclusion
#                    reads where the slot stands. A patient with no SSI holds
#                    no row here and so no stored death date: that patient's
#                    surgery on a kept stay, dated a death the wide read found
#                    on a dropped stay, is left to the recompute — the slot
#                    freezes the attribution of SSIs, not a death fact about a
#                    procedure no SSI stands on. A dataset whose slot is stored answers
#                    every SSI reader from it; a persisted dataset without it
#                    is attributed as it always was, over what it holds.
#
# The slot's entity gate is the validation pass itself: the verdicts and the
# attribution the slot stores are what the pass's wide read computed, so a
# dataset the pass did not run carries the slot as 0×0 columns, and one
# predating the slot carries no member at all — both read as today's
# re-computed attribution, which is the read path a persisted format is owed.
# The pass runs at full enrollment and event tiers alone, so every form field
# below stands whenever the slot can hold a row.
#
# The slot stores no `enrollment_key` for a row: the SSI form's own stay is
# outside the dataset exactly where the flag stands, so a stored link to it
# would name a stay the dataset does not hold; the cascade follows a row by
# its `attributed_key`, the procedure whose stay every figure groups it by.

ssiAttribution_cols <- with_entity_gate(
  list(
    schema_col("patient_key", integer()),
    schema_col("event_key", integer()),
    schema_col("occurredAt", as.Date(character())),
    schema_col(
      "infection_type", factor(),
      factor_levels = c("1", "2", "3")),
    schema_col("infection_present", logical()),
    schema_col(
      "sec_bsi", factor(),
      factor_levels = c("1", "0", "-1")),
    schema_col(
      "organisms_superf", factor(),
      factor_levels = c("1", "0", "-1")),
    schema_col(
      "organisms_deep", factor(),
      factor_levels = c("1", "0", "-1")),
    schema_col(
      "organisms_organ", factor(),
      factor_levels = c("1", "0", "-1")),
    schema_col("named_agent", logical()),
    schema_col("named_own_agent", logical()),
    schema_col("named_sec_agent", logical()),
    schema_col("named_agent_keys", list()),
    schema_col("named_agent_secondary", list()),
    schema_col("held_by_form", logical()),
    schema_col("form_holder_keys", list()),
    schema_col("holder_keys", list()),
    schema_col("attributed_key", integer()),
    schema_col("attributed_date", as.Date(character())),
    schema_col("same_date_keys", list()),
    schema_col("other_holder_keys", list()),
    schema_col("voided", logical()),
    schema_col("voided_by_key", integer()),
    schema_col("eligible", logical()),
    schema_col("attributed_is_death_procedure", logical()),
    schema_col("patient_death_date", as.Date(character())),
    schema_col(
      "shared_group", factor(),
      factor_levels = .procedure_group_levels),
    schema_col(
      "shared_stratum", factor(),
      factor_levels = .ssi_stratum_levels),
    schema_col("all_in_remainder", logical()),
    schema_col("flagged_rule_ids", list()),
    schema_col("from_other_period", logical()),
    schema_col("attributed_outside_period", logical())
  ),
  gate = .validation_pass_runs
)

get_ssiAttribution_schema <- function(opts)
  compile_schema(ssiAttribution_cols, opts)
