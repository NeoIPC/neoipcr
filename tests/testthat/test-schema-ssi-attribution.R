# Tests for R/schema-ssi-attribution.R — the stored SSI attribution slot's
# schema: its declared columns and the validation-pass entity gate that
# leaves them or a 0×0 member.

ssi_attribution_cols <- c(
  "patient_key", "event_key", "occurredAt", "infection_type",
  "infection_present", "sec_bsi", "organisms_superf", "organisms_deep",
  "organisms_organ", "named_agent", "named_own_agent", "named_sec_agent",
  "named_agent_keys", "named_agent_secondary", "held_by_form",
  "form_holder_keys", "holder_keys", "attributed_key", "attributed_date",
  "same_date_keys", "other_holder_keys", "voided", "voided_by_key",
  "eligible", "attributed_is_death_procedure", "patient_death_date",
  "shared_group", "shared_stratum", "all_in_remainder",
  "flagged_rule_ids", "from_other_period", "attributed_outside_period")

test_that("the SSI attribution slot exists exactly when the validation pass runs", {
  for (patient in c("no", "pseudo", "full")) {
    for (invalid in list(FALSE, TRUE, tibble::tibble(RULE_ID = 3L))) {
      opts <- dhis2_dataset_options(
        include_patient = patient, include_invalid_patients = invalid)
      slot <- neoipcr:::get_ssiAttribution_schema(opts)
      if (patient == "no" || isTRUE(invalid)) {
        expect_equal(ncol(slot), 0L)
      } else {
        expect_named(slot, ssi_attribution_cols)
        expect_type(slot$event_key, "integer")
        expect_type(slot$attributed_key, "integer")
        expect_s3_class(slot$occurredAt, "Date")
        expect_s3_class(slot$attributed_date, "Date")
        expect_s3_class(slot$patient_death_date, "Date")
        expect_identical(levels(slot$shared_group), .procedure_group_levels)
        expect_identical(levels(slot$shared_stratum), .ssi_stratum_levels)
        expect_type(slot$all_in_remainder, "logical")
        expect_identical(levels(slot$infection_type), c("1", "2", "3"))
        expect_identical(levels(slot$sec_bsi), c("1", "0", "-1"))
        expect_type(slot$named_agent_keys, "list")
        expect_type(slot$named_agent_secondary, "list")
        expect_type(slot$flagged_rule_ids, "list")
        expect_equal(nrow(slot), 0L)
      }
    }
  }
})

test_that("the slot appears and vanishes with the validation summary, the other member of the pass", {
  # The slot stores what the pass's wide read computed, so the two share
  # the entity gate.
  for (patient in c("no", "pseudo", "full")) {
    for (invalid in list(FALSE, TRUE, tibble::tibble(RULE_ID = 3L))) {
      opts <- dhis2_dataset_options(
        include_patient = patient, include_invalid_patients = invalid)
      expect_equal(
        ncol(neoipcr:::get_ssiAttribution_schema(opts)) > 0L,
        ncol(neoipcr:::compile_schema(
          neoipcr:::validationSummary_cols, opts)) > 0L)
    }
  }
})
