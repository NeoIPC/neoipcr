<!--
Version headings follow R's convention — `# neoipcr <version>`, one H1 per released
version — rather than the `## [x.y.z]` shape the other NeoIPC products use, because
this is a `NEWS.md` that R tooling reads.

The release workflow extracts the section whose heading matches the version being
released — the tag's, which its verify job has already checked against DESCRIPTION —
and publishes it as the GitHub Release body; the pull-request check extracts the
section for DESCRIPTION's version. So a release cannot be cut for a version this
file does not describe. When bumping DESCRIPTION, rename `(development version)` to
the new version in the same commit and open a fresh `# neoipcr (development version)`
section above it for the next changes.
-->

# neoipcr (development version)

* `import_dhis2()` now sends no tracker request whose answer could reach no
  row of the dataset: a metadata-only import sends none of the three, and an
  import that keeps the patients unvalidated and names no stay tier sends no
  stay request and, whatever its event tier, no event request either — the
  events are read through the stays they belong to. The returned dataset is
  what it was for every option combination; only the transfer shrinks.
* A department now counts as a test unit when any of its ancestors is flagged
  `IsTestunit` or stands in the `TEST_UNITS` group, not only when its own
  organisation unit is: the `IsTestunit` lookup no longer restricts its
  answer to units the `NEO_DEPARTMENT` group names, and the flag travels down
  the ancestor path every department read carries. Departments of a flagged
  hospital therefore leave an import with `include_test_data = FALSE` that
  stayed before, and carry `isTest = TRUE` with `include_test_data = TRUE`.
  A unit flagged above the account's capture units is still only detected
  through `TEST_UNITS` membership, as the `IsTestunit` lookup answers only
  units within the capture units' subtrees.

# neoipcr 0.0.0.9009

This version redefines the rates of the Partner and Reference Reports, builds the infectious-agent tables from the
released NeoIPC infectious-agent list, and adds the surgical site infection rate. The definitions stand in
`API-DESIGN.md`, section 13, to which the numbers in parentheses (§13.x) refer.

## What Existing Code and Stored Datasets Need

* **Datasets have to be imported and calculated again.** A raw dataset stored by an earlier version lacks the hierarchy
  keys that the calculations read (below) and is refused with the class `neoipcr_missing_hierarchy_pair`. Every stored
  reference dataset, and every stored department dataset that is to be benchmarked, was calculated under other
  definitions: `get_benchmark_data()` joins none of its tables with those of a dataset calculated now.
* neoipcr needs R 4.5, and dplyr 1.2.0, whose `recode_values()` it already called. It no longer suggests yaml.
* `get_organism_resistance_rate_table()` is renamed `get_infectious_agent_resistance_rate_table()`, its class
  `neoipcr_tbl_iarr`, and the slot `organism_resistance_rate_table` becomes `infectious_agent_resistance_rate_table`.
  `get_pathogen_taxonomy()` is removed. The new `get_infectious_agents()` gives the name and the concept of each code; no
  function gives the taxonomic ranks any more.
* `bootstrap_quantile_ci()` is removed, since no table takes an interval from it any more.
* The events table no longer holds the plain `department_key` and the hospital, country, and World Bank class keys above
  it. It holds a pair of each: `enrollment_department_key` and its counterparts for the department of the stay, and
  `event_department_key` and its counterparts for the unit at which the record was entered. The form tables take them
  through `event_key`. Patient records and enrolments keep their own keys.
* Every rate counts an infection and its days for the department of the stay, and a surgical site infection (SSI) in the
  period and for the department of the stay that holds the procedure it is attributed to. A period thus gains the SSIs of
  later readmissions and loses those that belong to a procedure of an earlier period, in every count of SSIs.
* `include_incomplete = "enrollments"` adds only the open stays to the completed ones. Cancelled stays, which came with
  them before, are asked for with the new option `include_cancelled_enrollments = TRUE`.
* The pseudonymized tiers hold what the calculations read, where they held little but keys before: the patient attributes
  that `patient_columns` names, the dates of enrolments and events, the event types, the infectious agents with their
  resistances, and the substances with their days. **Check what a pseudonymized dataset holds before you share it.**
  `surveillance_end_from` and `surveillance_end_to` narrow such an import too, where they had no effect, and `"id"` in
  `patient_columns` is refused there (`neoipcr_patient_id_needs_full_tier`).
* Every calculation refuses a dataset that holds a cancelled stay, a deleted record, or a patient without a stay, or that
  cannot tell whether it does (class `neoipcr_unmet_import_options`). Such records went into some figures and not into
  others. The new `filter_for_calculation()` drops them with everything keyed to them and recounts the reconciliation
  summary, and the validation summary's rows for all rules, over what remains. `validate()` still accepts such datasets,
  except a patient table imported with `include_deleted = TRUE` that carries no `deleted` column.
* `calculate_department_data()`, `calculate_reference_data()`, and the table functions that divide by patient-days refuse
  an import whose patients lack `birth_weight` or `total_gestation_days`, which `birth_weight` and `gestational_age` in
  `patient_columns` bring.
* `calculate_reference_data()` takes the new argument `edition` before `use_cache`, so a call that passed `use_cache` by
  position has to name it.

## Import

* An import at the pseudonymized tier is validated, with an exception list too, and calculated like a full one.
  `import_dhis2()` runs its validation pass on the full enrolments and events whatever tiers are asked for, so that both
  imports remove the same records, and both calculations give the same figures over either. Under
  `include_patient = "pseudo"`, `patient_columns` has to name `birth_weight` and `gestational_age` for them.
  `validationResults` hold `NA` for a context value that comes from a column the tier leaves out. `validate()` itself still
  needs the enrolments and events at the full tier. An import that validates now needs a department tier, `"pseudo"` or
  `"full"`.
* The validation pass reads every stay of a patient within the import's departments before the reporting period narrows
  the dataset, the open ones included. So rules 19 and 49 judge an infection against a surgical procedure or an earlier
  infection of a stay outside the period too, and what they leave out no longer depends on where the period begins. An
  overlap with a stay outside the period (rule 17) still goes unseen. The returned dataset holds the stays that the options
  ask for, and findings and counts cover only these.
* An error of rules 19, 29, 30, 33, 34, 37, 38, and 49 now removes the infection it flags and keeps the patient; every
  other error still removes the patient.
* New slots of the imported dataset: `ssiAttribution` holds, for each completed SSI attributed to a procedure, that
  procedure, SSIs recorded on a readmission after the period included, and every SSI figure reads it (§13.10.1);
  `validationExempted`, `validationRemovals`, `editionClassValues`, and `reconciliationLog` hold what the validation and
  reconciliation summaries are recounted from when a dataset is narrowed after the import; and `filteredAdmissions` names,
  by key alone, the admission forms that the eligibility filter took out, which rule 75 does not judge.
* `import_dhis2()` reads servers of the DHIS2 lines 2.42 and 2.43: `neoipcr_supported_versions()` names 2.42.7.1 and
  2.43.3.0, and 2.41.11.0 in place of 2.41.9.0. On 2.42 and later, the paging parameter sent before returned only the
  first 50 records of a result; the import now sends the one that each line reads.
* `import_dhis2()` refuses a read of patients that the server cut off at its row limit, 50,000 by default, which DHIS2
  does without a word (`neoipcr_tracked_entity_limit_reached`), and one whose completeness it cannot check
  (`neoipcr_tracked_entity_limit_check_failed`). Where the server does not disclose its limit or gives no usable count, it
  warns and goes on (`neoipcr_tracked_entity_limit_unverified`).
* The departments are read by one request per capture unit of the account. On DHIS2 2.42.0 to 2.42.7.1 and 2.43.0 to
  2.43.2.1, a defect of DHIS2 (DHIS2-22383) gave an account with capture units in separate subtrees no departments at all.
  An account without a capture unit is refused (`neoipcr_account_without_capture_unit`).
* An import scoped to departments or a trial asks for the events of the stays it keeps, so that a form of such a stay that
  was recorded at another unit is no longer missing.
* `isTest` marks the patients, enrolments, and events of an import with `include_test_data = TRUE` at every tier, by the
  unit at which each stands, and is never `NA`. Tables below them, the notes included, take it through their key. An
  instance whose org-unit group `TEST_UNITS` is empty can be read.
* `dhis2_dataset_options()` refuses options that led to a wrong or empty dataset without an error:
    * a `surveillance_end_from` or `surveillance_end_to` that is neither a date of a whole day, a string written as
      YYYY-MM-DD, nor `NULL`, and a period that ends before it begins (`neoipcr_invalid_surveillance_end_options`);
    * a bound of a birth weight or gestational age that is no whole number from 0 up, and a lower bound above the upper one
      (`neoipcr_invalid_range_options`);
    * `include_deleted = TRUE` with an entity at the pseudonymized tier, which carries no `deleted` column to tell deleted
      records by (`neoipcr_unmet_import_options`).
* The import refuses metadata that place a substance in two groups of the World Health Organization's Access, Watch,
  Reserve (AWaRe) classification or of the 4th level of the Anatomical Therapeutic Chemical (ATC) classification
  (`neoipcr_metadata_double_group_placement`), and metadata that place a country in two World Bank classes of one fiscal
  year (`neoipcr_metadata_double_world_bank_class`). The stays of such a country stood several times in the dataset, so
  that the validation removed all its patients.
* An import with a `country_filter`, `include_country`, or `include_world_bank_class` ends with an error that names the
  organisation unit group `COUNTRY` and these options where the server's metadata lack the group or it holds no country
  (`neoipcr_metadata_countries_missing`). An import with `include_country = "pseudo"`, or with a `country_filter` or a
  World Bank class beside countries that the dataset does not name, runs, where it ended with an error.
* The `token` argument of `dhis2_connection_options()` and `NEOIPC_DHIS2_TOKEN` accept DHIS2 personal access tokens of
  version 2 (`d2p_`), which DHIS2 issues from 2.41 on, beside version 1 (`d2pat_`), and check their whole shape.
* `dhis2_connection_options()` asks for a username and a password where a personal access token does not work, as it does
  without one: where the value is no token and names no file with one, and where the server refuses the token. A message
  says where the token came from and what is wrong with it, as far as the server gives a reason, which DHIS2 2.40 does not.
  Where `NEOIPC_DHIS2_USER` is set, its account takes the place of a token of `NEOIPC_DHIS2_TOKEN` that does not work. To
  find out whether the server takes a token, the function sends it one request, only where somebody can answer.
* `dhis2_connection_options()` also asks in a script that `Rscript` runs in a terminal, where it asked in an interactive
  session alone. It asks nobody in a service, on a build server (where `CI` is set), or while knitr runs, nor where the
  option `rlib_interactive` or `rlang_interactive` is `FALSE`; a token that neoipcr cannot use is an error there
  (`neoipcr_invalid_token`), as are missing credentials (`neoipcr_no_credentials`). In a script on Linux and macOS a
  question waits 5 minutes for its answer; on Windows it waits without an end, for which the help gives the settings that
  turn the questions off.
* `NEOIPC_DHIS2_PASSWORD` is the password of `NEOIPC_DHIS2_USER` and of the argument `username` alone: whoever types a
  username is asked for the password as well. An empty `NEOIPC_DHIS2_PASSWORD` counts as none.
* The options of a returned dataset keep an exception list only where `include_patient` and `include_department` are both
  `"full"`, since the list names patients by their id and departments by their code. Elsewhere they hold
  `"exception_list_applied"` in its place. A `department_filter` stays in the options at every tier, as the help of
  `dhis2_dataset_options()` now says.
* The error of an answer that is no valid JSON gives the endpoint, the status, and the size, and nothing of the answer
  itself.
* The help on `include_user` says what the `storedBy` columns hold: from DHIS2 2.41.9, 2.42.6, and 2.43.1, the name of the
  authenticated user for a record written through the tracker API, and the value that the client sent for one written
  through the older interfaces, which Tracker Capture uses.

## Validation Rules

* New errors and warnings, a warning keeping the record:
    * rule 63, an error: the slots of one substance add up to more days than the form's patient days;
    * rules 64 and 65, warnings: an event recorded under another department than its stay, and a patient record under a
      department at which none of the patient's stays stands;
    * rules 66 to 69, warnings on a surgical procedure: wound class I although one of its codes opens a tract; an approach
      code alone; a code that no procedure group takes or whose group depends on what was done; and a percutaneous abdominal
      drainage;
    * rules 70 to 72, warnings on what the attribution of an SSI cannot settle: another procedure's window holds the
      infection too; two or more procedures of one date hold it; or a procedure's window holds it, but no procedure can
      take it, which leaves it out of the SSI rate alone;
    * rule 73, a warning: a gestational age without a birth weight;
    * rule 74, a warning: a completed surveillance-end form leaves one of its eight day counts blank, one finding per count.
      A stated 0 is no blank;
    * rule 75, a warning: a completed form leaves blank another compulsory answer that the calculations read, such as a
      procedure's main code, the device association of a pneumonia, or the type of an SSI, one finding per answer. The
      figures leave such a record out or take the blank for a No; `?validate` lists the answers.
* Rules 12 to 15 judge every infection and surgery form against the part of its stay that is known: also where the stay
  has no admission form, then from the enrolment date, or no surveillance-end date, then its beginning alone. As errors,
  they can remove patients whose forms went unjudged before.
* Rule 18 also flags a completed surveillance-end form that stores no value at all.
* Rules 29, 30, 33, 34, 37, and 38 derive the day of life, from the admission form and the dates, and the day of the stay,
  from the dates, instead of reading the values stored on the infection form, which can be stale or missing. Rules 30, 34,
  and 38 judge every admission type, only type 3 before, so an exception for an infection of an inborn infant on day of
  life 1 or 2 now needs a record for rule 30, 34, or 38 as well as one for rule 29, 33, or 37.
* Rule 49, the repeated infection, counts its 14 days from the previous infection of the type that is itself no repeat or
  that an exception keeps. Of two on one date, the one without a confirmed infectious agent is the repeat, and of two alike
  the one created later.
* No rule judges a cancelled stay or counts it as another or an earlier stay of its patient. This holds for `validate()`
  too, on a dataset imported with `include_cancelled_enrollments = TRUE`. Rules 19 and 49 read only completed forms.
* A record of an exception list that matches nothing in the dataset exempts nothing. On a dataset with missing record keys,
  it exempted every finding without a key.
* `read_validation_exceptions()` names a value that it cannot read by its column and line, not by the value itself. It also
  refuses a last row with too few fields in a file that does not end its last line; it left such a row out without a word,
  so that the exception exempted nothing.
* The three rows of `validationSummary` for all rules together, those without a `rule_id`, say what became of the dataset.
  Their `n_removed` counts everything that the validation of `import_dhis2()` took out: the patients removed, all their
  admissions and forms and not only the flagged ones, and the infections that a rule removes alone. Their `n_exempted` and
  `n_warned` count only records that are still in the dataset. The rows of the single rules count as before.
  `metadata$validation_summary_version` is 2 for this count, in the calculated datasets too; a dataset without it was
  imported while these rows counted the records that the findings concern.

## Rates, Intervals, and Flags

* Every table counts the stays, days, and events by the same rules (§13.1.5, §13.3 to §13.7):
    * a stay without an antibiotic entry counts in the patient-days, from which it was missing;
    * an antibiotic entry without days adds none, instead of making its sum missing;
    * a stay whose patient-days are unknown drops out, with its events, of every figure over patient-days or device-days, and
      one whose form leaves the days of a device or factor blank drops out only of the rows that need these days;
    * a rate over a denominator of 0 is `NA`, never `Inf` or `NaN`.
* The intervals account for the clustering of events and days within patients, and in a reference within departments
  (§13.1.4): an exact Poisson (gamma) interval for a rate and an exact binomial (Clopper-Pearson) interval for a share, on
  counts divided by a design effect. Each limit of a pooled figure, and of a department's own mean days per exposed
  patient, takes the design effect that the figure would have there, since departments that differ alike differ more the
  higher the rate, or the closer the share to 50 per cent. A reference's pooled figure has no interval from fewer than 5
  departments, for a 0, or for a share of 100 per cent. `get_cumulative_incidence_table()` keeps its Wilson interval,
  without the flags below.
* A reference's figure over SSIs alone needs more for its interval, so that single departments' counts stay protected: a
  row of the SSI rate at least 8 departments and 100 procedures, and any other such figure these in the overall rate and
  at least 20 infections of its own. A figure below keeps its counts and its value, shows no quartiles, and is marked in
  `below_interval_minimum`, or in `few_departments` where fewer than 5 departments contribute.
  `metadata$ssi_rate_interval_minimum` gives the three numbers.
* A reference stores the departments' quartiles and the limits of all intervals at one decimal, the limits rounded
  outwards, and those of a share flagged as sparse in whole per cent. The upper limit of a rate or ratio has at most two
  digits from 10 on where fewer than 8 departments contribute or the row is flagged as sparse.
* Each figure but the share followed up for a secondary BSI carries flags and what they rest on (§13.1.2): `no_interval`,
  `few_departments`, `sparse_data`, `df_low`, and `few_patients`, and in a department's table `effective_value`, `ci_df`,
  and `n_contributing_patients`. The new argument `sparse_threshold` of the calculation functions sets the effective count,
  or for a share in per cent the effective denominator, below which `sparse_data` marks a figure, 16 by default; a figure
  without an interval is always marked. `get_benchmark_data()` refuses to join datasets calculated at different thresholds
  (`neoipcr_benchmark_thresholds_differ`).
* `calculate_department_data()` takes a reference dataset over the whole range as the new argument `ref`. A figure that is
  too small to estimate its own design effect, a 0 included, then takes the one that the reference stores for the row in
  `design_effect`, or for the row above it, so that its interval no longer reads as if its events were independent. A
  reference over a class or range is refused as `ref`.
* The departments' quartiles are shown only where at least 15 departments enter a row, 5 before, and, as before, their
  median denominator is large enough to expect 1 event. All tables use the same departments: those with at
  least 50 days, or 5 of a counted denominator, at a rate of 0 where they had no event; several tables left these out.
  `quartile_departments` gives their number. The intervals of the quartiles run between two departments' rates in place of
  the bootstrap; a side that would rest on the lowest or highest department alone is open, its limit `NA` and its flag
  (`q1_ci_lower_open` and its siblings) `TRUE` (§13.1.4). `entering_departments` and `zero_departments` give the
  departments behind these intervals and those of them at 0, and `q1_zero_note` marks a first quartile whose interval they
  leave at [0, 0].
* The incidence densities (`get_incidence_density_rate_table()`) divide primary sepsis/BSI into `bsi_recognized`,
  `bsi_commensal`, and `bsi_clinical`, and NEC into `nec_surgical` and `nec_medical`. Both calculated datasets give
  `n_patients_with_severe_infection`.
* The exposure rates (`get_usage_density_rate_table()`) gain a row for the substance-days without an AWaRe category (Not
  classified) and the Access, the Watch, and the Reserve share of all substance-days (`access_share`, `watch_share`, and
  `reserve_share`).
* The new `get_patients_exposed_table()`, stored as `patients_exposed_table`, gives for each device and factor the share of
  patients exposed and their mean days of exposure, each with its interval (§13.6.2).
* The antibiotic use (`get_antibiotic_utilization_table()`) stands per 1000 patient-days, as the NeoIPC Core Protocol
  defines it, 100 before. Each row also gives the share of the patients given any antibiotic who received the substance or
  group (`n_receiving`, `n_any_antibiotic`, `pooled_share`, and their siblings). Substances without an ATC group stand under
  a last group row, "No ATC group".
* `get_secondary_bsi_rate_table()` counts a secondary BSI only where the follow-up is answered Yes and a finding names an
  infectious agent, and gives beside each rate the share of the infections that were followed up (`followup_pooled` and its
  siblings). The counts behind it are the new export `get_secondary_bsi_rates()`.
* `include_quartiles = FALSE` builds a department's own table from an import, with intervals that rest on its patients, and
  `TRUE` a reference table.

## Infectious Agents

* The infectious agents are classified by tables built from a release of the NeoIPC infectious-agent list and its reporting
  classification, which `neoipcr_supported_versions()` names as `infectious_agents`. The table used before gave some codes
  to other taxa and lacked others, whose findings dropped out of the tables whose rows are infectious agents.
* A code that the list lacks raises a warning of class `neoipcr_unknown_infectious_agent_code`, in the calculations and in
  `get_infectious_agents()`.
* An infection has an infectious agent only where a finding names one; a slot that holds only a companion value, such as a
  resistance category, no longer counts as one. A slot counts only where the form asks for it, and an infectious agent once
  per infection (§13.8.1).
* The tables whose rows are infectious agents come in two versions, by the new argument `rows`: `"groups"`, over the
  reporting groups, with summary rows by Gram reaction and oxygen requirement, and `"ontology"`, over every level of the
  list. Calculated datasets carry both, the second as slots ending in `_ontology_table`. `node_id` names a row across
  releases of the list; the columns `taxon` and `.ontology_path` are gone (§13.8.2).
* A reference has a row only for an infectious agent, a group, or a summary value of which at least 3 departments found
  one, since a rare infectious agent can point to a single department. In the table of the infectious agents detected, a
  last row beneath each node with rows left out, "Further infectious agents, not shown" (`node_id` ending in
  `~not_shown`), gives the number of the infections with one of them and nothing else.
  `metadata$infectious_agent_minimum_departments` gives the 3. Where fewer than 3 departments found an infectious agent to
  which a resistance category applies, as can be with MRSA, the category's Totals and its completeness of testing are
  withheld.
* In a reference, a row whose resistance only 1 or 2 departments found shows no number of it, and
  `resistant_in_few_departments` is `TRUE`; its denominator and the share tested stand. A department's own tables give
  every number.
* `get_infectious_agent_detection_rate_per_agent_table()` gives the share of the confirmed infections in which an infectious
  agent of the row was found, for all infection types and, over the reporting groups, for each, and a Total of the
  infectious agents per 100 infections, whose upper confidence limit never exceeds what a form can name: 300 for primary
  sepsis/BSI and NEC, 600 for pneumonia, SSI, and all types together.
* `get_infectious_agent_detection_rate_per_inf_type_table()` gives two shares for primary sepsis/BSI, pneumonia, and SSI: how
  many were tested, which the form does not tell for sepsis, and how many of the tested were positive. NEC and the row for
  all types are gone (§13.8.4).
* `get_abr_infection_rate_table()` gives infections with a resistant infectious agent per 1000 patient-days, a share of the
  infections with an infectious agent before, and leaves out of a row the departments that found its infectious agents but
  tested none of them (§13.8.5).
* `get_infectious_agent_resistance_rate_table()` counts infections with a result, each once (`total`, named `ia_tst_tot`
  before), and gives the share tested beside the rate (`tested_pooled` and its siblings) (§13.8.6).
* `get_resistance_test_rate_table()` counts a blank as not tested (§13.8.7).
* The list decides to which infectious agents a resistance category applies. Methicillin-resistant *Staphylococcus aureus*
  (MRSA) thus covers the *S. aureus* complex, *S. argenteus* included.

## Surgery and Surgical Site Infections

* Surgical procedures fall into 8 groups by body site, which replace the 7 categories in `pro_cat` and in the surgical
  counts. The new `get_procedure_group()` gives the group of a procedure from its codes. All codes count, whichever was
  entered as the main one; a procedure whose codes no group takes counts nowhere until they are corrected (§13.9).
* The surgery tables give the share of the patients operated on (`pooled_share`) and the operations per patient operated on
  (`pooled_operations`), in place of the procedures per 100 patients (`pooled`), each with its interval and quartiles under
  the same suffix. `n_patients`, `n_patients_operated`, and `n_operations` replace `n`.
* A reference's surgery table joins the groups in which fewer than 3 departments operate into one last row, `"joined"` in
  `pro_cat`, whose groups `joined_groups` names. Where fewer than 3 departments operate at all, the overall row and the
  three surgical totals are withheld, and neither this table nor that of the SSI rate has another row (§13.9.3).
* An SSI is attributed by date to the patient's most recent procedure whose 30- or 90-day window holds it, in any stay
  (§13.10.1).
* The new `get_ssi_rate_table()` gives the SSIs per 100 surgical procedures, overall, by depth, by procedure group, and by
  stratum of infection risk within a group. `get_ref_ssi_rate_table()` gives them for a reference, with the quartiles of the
  overall rate, and suppresses cells that rest on too few procedures or departments (§13.10.4). Both calculated datasets
  carry the table as `ssi_rate_table`; a benchmark takes that of a single department beside the reference's.

## Reference Datasets

* The new argument `edition` of `calculate_reference_data()` calculates the reference of a birth-weight class or a
  gestational-age range from an import over the whole range: one of the names "500–999 g", "1000–1499 g", "24–27 weeks", and
  "28–31 weeks", or a list of the four range options (`neoipcr_invalid_edition` where it is malformed). The validation and
  reconciliation summaries count the edition's own patients. Such a dataset holds only the tables that its report prints
  (§13.11.2). An import that was itself bound to a range is refused, with an edition or without.
* A reference dataset withholds the figures that could tell a single department's, by the rules of §13.1.6, §13.10.4, and
  §13.11.2, and names them by table, part, and row in the new slot `withheld`, never by value. `withhold_cells()` withholds a
  further cell; withholding the overall SSI rate withholds the figures that depend on it as well.
  `write_json()` and `withhold_cells()` refuse a dataset in which a withheld cell still holds a value
  (`neoipcr_withheld_value`), and they, `calculate_department_data()`, and `get_benchmark_data()` refuse one whose index is
  damaged (`neoipcr_malformed_withheld_index`).
* The new `calculate_unwithheld_reference_data()` calculates the same without the withholding of §13.1.6 and §13.11.2, to
  audit a published dataset; what the SSI rate withholds (§13.10.4) stays withheld. Without an edition, it also takes an
  import bound to a range. Its result is marked, and the functions that serve reports refuse it
  (`neoipcr_unwithheld_reference`).
* The new slot `table_contributors` gives the number of departments and patients behind each pooled table and row (§13.1.6).
  A damaged slot is refused (`neoipcr_malformed_contributors_slot`).
* The counts of patients, admissions, patient-days, infections, and surgical procedures are totals alone, without their
  mean and quartiles over the departments. `get_benchmark_data()` drops these from an older reference.
* A stay without a department no longer counts as a department of its own in `n_departments`. No import returns such a
  stay, so this concerns only datasets assembled otherwise.
* Both calculated datasets give `n_patients_without_birth_weight`, the number of patient records without a recorded birth
  weight, but not over a birth-weight class or a gestational-age range. `withhold_cells()` withholds it with the figure of
  birth weights (§13.2).
* No figure of birth weight or gestational age in a reference singles out, by itself, an infant closer than its bin of
  50 g or its completed week (§13.11.1). A reference's counts per bin (`frequency`) and its curve, calculated from them,
  end where the infants beyond come from too few departments or mostly from one, and a mark that would give an infant's
  value stands at its bin. A department's figure keeps all its counts and its exact curve. The values of a curve no longer
  add up to 1, but to the share of the curve that its grid points cover. Gestational age is read in completed weeks.

## Benchmark Datasets

* Calculated datasets stamp each table with the version of its definitions and with digests of what it read of the
  infectious-agent list and of the classification of the substances (`metadata$rate_definitions`).
  `get_benchmark_data()` joins a table only where the stamps match, lists the others in `not_comparable`, and warns
  (`neoipcr_tables_not_comparable`) (§13.1.7). `metadata$infectious_agent_tables` names the release of the list.
* A row that one dataset lacks stands at a rate of 0 where that dataset has the row's denominator, with a department's
  interval, and empty where it has none. Two kinds of rows stay empty in every case: a row of the infectious agents that a
  reference lacks, on its side, and a row of the surgery table or of the SSI rate, on either side. The tables whose rows
  are infectious agents are joined on `node_id` and take the order of the reference.
* A reference dataset has to be passed under a name (`neoipcr_unnamed_benchmark_dataset`).
* A table function given a calculated dataset that lacks its table says so (`neoipcr_table_not_in_dataset`).

## Cache

* Under `use_cache = FALSE`, the calculations compute what their tables share only once, on a cache of their own, and leave
  the cache of the dataset as it was. A cache that version 0.0.0.9008 or an earlier one filled is not read.

# neoipcr 0.0.0.9008

* Validation rules have a severity, which the new `validation_rule_severities()` lists. An error flags
  a record the analyses cannot use as recorded; a warning flags one they can, although it may hide a
  mistake the record cannot prove. The validation pass of `import_dhis2()` runs both. It removes the
  patients an error flags and keeps those only a warning flags. It reports a warning's findings in
  `validationResults` and counts the records a warning flags in the new `validationSummary` column
  `n_warned`, whether or not an error removed their patient. Rules 43 and 44 (an enrolment open for
  more than 120 days) and rule 54 (a substance recorded in two slots of a surveillance-end form) are
  warnings, so the pass no longer removes a patient they flag.
* The new rule 62, an error, flags a substance whose slots on a surveillance-end form add up to more
  days than the form's antibiotic days, one finding per substance and form. It records the substance
  (`substance_code`, `substance`), the sum (`substance_days`), and the antibiotic days (`ab_days`).
  Separate treatment courses cannot add up to more than the antibiotic days, so such slots count days
  twice or wrongly. Only slots that hold days count, and the rule is skipped on a dataset without the
  antibiotic days.
* Rule 54's findings carry what tells a substance recorded once per treatment course from a course
  entered twice: each slot's days as stored (`days`, `days_other`), their sum over all the substance's
  slots on the form (`substance_days`), and the form's antibiotic days (`ab_days`). A value the form
  does not hold is recorded as `NA`, and the pair is reported all the same, also where the
  surveillance-end event has no form data or the dataset lacks the antibiotic days. A pair whose two
  slots hold days that together with the substance's other slots exceed the antibiotic days is rule
  62's, not rule 54's, also in a `validate()` call that does not select rule 62. An exception record
  for rule 54 therefore no longer exempts such a pair; only a record for rule 62 does. The records for
  rule 54 in a stored list need review: `validation_exception_usage()` shows those that now exempt
  nothing, and each that still holds is to be written for rule 62.
* `validate()` returns, beside `rules_skipped`, the rules it ran as the attribute `rules_run` and the
  findings its exceptions exempted as `findings_exempted`. The new `validation_summary()` counts a
  result's flagged and exempted records per rule and record kind, as `import_dhis2()` stores them in
  `validationSummary`, which it now derives from `findings_exempted` rather than from a second pass of
  its own.
* The new `validation_exception_usage()` says, for each record of an exception list that concerns the
  dataset's departments, whether it matches a record of the dataset and how many records it exempted,
  so that a list's records that match nothing or exempt nothing can be found. A list with department
  codes needs a dataset that carries them (`include_department = "full"`).
* `read_validation_exceptions()` refuses a file that is not UTF-8 text, such as a UTF-16 export or a
  file with a byte another encoding wrote, as `neoipcr_invalid_exception_list`, like its other defects.
  Such a file used to fail with an error of another class.

# neoipcr 0.0.0.9007

* `import_dhis2()` reconciles, before its filters and its validation pass, the stored values the NeoIPC
  coordinating centre is responsible for: values Tracker Capture derives itself and the partner team
  never chooses, and values it keeps in a section it hides. The client assigns a day of life whenever it
  processes a form while it can still be edited, and saves it, so a different stored value survives only
  on a completed form, which it shows read-only as stored until the form is reopened, or where the value
  was stored around the client; it computes the total gestation days into a field the partner cannot
  edit. Reconciliation 1 gives day of life 1 to the admission form of an infant admitted from the
  delivery room or on the day of birth (admission types 1 and 2), as the client does, unless the import
  read an earlier enrolment of the patient, even one a reporting period leaves out, which rule 47
  reports where the dataset holds both; reconciliation 2 derives again from day 1 the day of life of an
  infection or procedure form on an enrolment whose admission reconciliation 1 repaired, where the
  client derived it from the stored admission value or it is missing; reconciliation 3 computes the
  total gestation days from a gestational-age text in the format the registration form requires where
  the stored total differs from it or is missing; reconciliation 4 removes a total outside 140 to 349
  days beside no text in that format; reconciliation 5 removes the secondary-BSI infectious agents of a
  surgical site infection form whose secondary-BSI item is not Yes; reconciliation 6 removes the
  infectious agents of a sepsis form recorded as culture-negative, unless the form names an infectious
  agent and would not then meet the clinical-sepsis definition, in which case it is reported and kept
  as stored. The reconciliation reads the import's own links and dates, so it reconciles the same
  records under the pseudonymized tiers as under the full ones. It also runs under
  `include_invalid_patients = TRUE`, which leaves out the pass, and under
  `include_ineligible_patients = TRUE`, which leaves out the eligibility filters. A repaired value's
  audit fields (`_storedBy`, `_createdBy`, `_updatedBy`, `_createdAt`, `_updatedAt`) are missing, since
  they describe the value as stored.
* `dhis2_dataset_options()` gains `reconcile`, `TRUE` by default, so every import reconciles unless it
  asks otherwise. `reconcile = FALSE` keeps every value as stored, which a copy of the stored record under
  Article 15 of the GDPR requires: a consumer that produces one must now pass it. An earlier neoipcr
  rejects the argument.
* A dataset carries the reconciliation's counts in `reconciliationSummary`: one row per reconciliation,
  in the order of `reconciliation_ids()`, zero counts included, with the kind of record it acts on
  (`record_kind`: `patients`, `enrollments` or `events`) and the distinct records of the returned dataset
  it repaired (`n_repaired`) and reported without repairing them (`n_reported`). A record reconciled and
  then left out, outside the reporting period or removed by a filter or by the pass, is not counted, so
  the summary describes the dataset it comes with. A count is `NA` where the import could not read the
  records the reconciliation acts on, so that 0 always means it read them and found none to change:
  reconciliations 1, 2, 5 and 6 act on the forms and count `NA` under `include_enrollment` or
  `include_event` `"no"`. The slot is 0×0 under `reconcile = FALSE` or without patients.
  `calculate_department_data()` and `calculate_reference_data()` carry it, and `get_benchmark_data()`
  carries it under each dataset's name. A raw dataset written before the slot existed is still
  accepted, its calculated dataset carrying `NULL` in the slot; a slot of another shape is refused with
  class `neoipcr_malformed_reconciliation_summary`.
* `reconciliation_details()` lists, record by record, what the reconciliations repair or report, with
  the stored value and the one that takes its place, on a dataset imported with every record and every
  value as stored: `reconcile = FALSE`, `include_invalid_patients = TRUE`,
  `include_ineligible_patients = TRUE`, no range filter and no reporting period, the full patient,
  enrolment and event tiers, and the gestational age among `patient_columns`. Any other dataset is
  refused with class `neoipcr_reconciliation_needs_stored_values`, naming what is missing.
  `reconciliation_ids()` lists the reconciliations, for a consumer that keeps a label for each.
* The eligibility and range filters and the validation pass judge the reconciled values, so the figures
  of the Partner and Reference reports can change; the admission filter now runs after the forms are
  read and reconciled. Reconciliation 1 keeps a type-1 or type-2 first admission stored with a day of
  life above 120, which the admission filter used to drop. Reconciliation 3 can move a patient across the
  eligibility bound of 224 days in either direction. Reconciliations 3 and 4 change which patients pass
  `gestational_age_from` and `gestational_age_to`, a total set to missing passing neither.
  Reconciliation 4 turns a stored total of 0 into a missing one, so that a patient with a birth weight
  of 1500 g or more is no longer eligible, and one without a birth weight is reported under rule 57, or
  under rule 58 where it records a text in the wrong format. After reconciliation 5 a surgical site
  infection whose secondary-BSI item is not Yes no longer counts as one with a secondary BSI.
  Reconciliation 6 counts a repaired culture-negative sepsis as an infection without an infectious
  agent, and its infectious agents no longer enter the figures built from them.
* Four rules extend the validation pass. On the patient record, rule 58 flags a gestational-age text in
  a format other than the one the registration form requires, two digits for the completed weeks, 20 to
  49, a plus sign and one digit for the days, as in `25+4`; its finding records the text as stored,
  which the import's `validationResults` keeps only where the returned patients carry the gestational
  age and records as `NA` otherwise. On the completed infection forms, three rules check the case
  definition Tracker Capture checks when a form is completed: rule 59 a sepsis form that records no
  infectious agent and does not meet the clinical-sepsis definition (no positive culture, intravenous
  antibiotic therapy for five days or more initiated, and at least two features of generalized
  infection, the laboratory findings counting as one together), a form with neither a negative culture
  nor an infectious agent included; rule 60 a necrotizing enterocolitis form without either at least
  one imaging and one clinical finding or at least one surgical finding; rule 61 a surgical site
  infection form that does not meet the definition of the depth it records. The three read an empty
  item as the client reads it and judge only completed forms. None of the four is an eligibility rule,
  so the import's pass removes the patient of a record any of them flags, whatever
  `include_ineligible_patients` holds. The definitions of a laboratory-confirmed sepsis with a common
  commensal and of pneumonia are not checked: they rest on the client's classification of infectious
  agents, which differs from the package's. The context fields of each rule are listed on `validate()`.
* Rule 57 flags a patient only where the gestational-age text is missing as well, an empty text counting
  as missing: a text, even one in the wrong format, is a recorded gestational age, and rule 58 reports
  the wrong format. The pass reads the text whatever `patient_columns` selects, and a later `validate()`
  on a dataset without it skips rule 57.
* The eligibility filter and the range filters `gestational_age_from` and `gestational_age_to` judge,
  where the stored total gestation days are missing, the total the registration form computes from a
  gestational-age text in the required format, so that under `reconcile = FALSE` a patient whose only
  gestational age is such a text is judged by it; its stored values stay as they are. The import reads
  the text for the filters whatever `patient_columns` selects and drops it again unless selected.
* The documentation of `validate()` names the NeoIPC coordinating centre where it said "the network".

# neoipcr 0.0.0.9006

* `import_dhis2()` with `include_timestamps = TRUE` no longer fails on the events. It parses the
  timestamps the events schema declares as date-times — `scheduledAt`, `completedAt`, `createdAt`,
  `createdAtClient`, `updatedAt` and `updatedAtClient` — where it used to parse every column whose name
  ends in "At", `occurredAt` among them, which is a date by then.
* `substanceDays` carries the audit fields of both of a slot's data values when they are requested:
  under `include_user = "pseudo"` or `"full"` the user keys in `substance_code_storedBy`,
  `substance_code_createdBy`, `substance_code_updatedBy` and their `days_` counterparts, under
  `include_timestamps = TRUE` the date-times in `substance_code_createdAt`, `substance_code_updatedAt`
  and theirs — the same companions the per-event-type data tibbles carry for each field. An import
  that requested either used to fail on these fields. A slot stays one row when its substance and its
  days were entered by different users or at different times.
* `import_dhis2()` with `include_user = "pseudo"` or `"full"` no longer fails on records without a
  creator. DHIS2 leaves out a user field that is empty on every record it returns, and `createdBy` and
  `updatedBy` are empty on every record created before the instance was upgraded to DHIS2 2.36 (events)
  or 2.37 (enrolments, tracked entities), which added them without filling them in for existing records.
  An import whose patients, enrolments or events were all created before that upgrade, or that carried
  no `storedBy` on its patients, or no creator on its event or enrolment notes, used to stop; each such
  field now reads as NA.
* `import_dhis2()` with `include_notes = "enrollments"` no longer fails. It matched the notes to their
  enrolment on the DHIS2 enrolment id, which the enrolments carry only when they are read in full and
  `include_dhis2_ids` asks for it, so every import without those ids, and every import of pseudonymized
  enrolments, stopped. The notes now follow the enrolments whatever `include_dhis2_ids` holds, and leave
  the dataset with them. Under pseudonymized enrolments their patient and department keys are empty, as
  on the other tibbles below a pseudonymized parent.
* The eligibility filter no longer takes a missing value for ineligibility, so what it used to drop
  silently now reaches the validation pass and is counted in `validationSummary`. An admission form
  without a day of life stays: on an admission of type 3 rule 46 reports it and the pass removes the
  patient, where the filter used to remove the form before the pass could see it and the enrolment
  then left with the orphan removal, unreported; on types 1 and 2, admitted on the day of birth, the
  admission stays in the dataset. Only a recorded day of life above 120 leaves. The patient filter
  used to drop a patient with neither birth weight nor gestational age the same way; it now keeps that
  patient for the pass. A patient whose one recorded criterion fails while the other is missing is
  still left out as ineligible, as registration treats it, now by an explicit condition rather than
  by the comparison's missing result.
* Rule 57 flags a patient with neither a birth weight nor a gestational age, whose eligibility
  cannot be established. It is not an eligibility rule, so the pass applies it whether or not
  `include_ineligible_patients` is set. The pass reads the birth weight and the total gestation days
  whatever `patient_columns` selects, as it does the multiple-birth flag and the number of infants
  for rule 56, and drops them again unless selected.
* `import_dhis2()` keeps a patient that records none of the selected patient attributes, with those
  columns missing. Each patient's row used to be built from its attribute values, so such a patient
  left the dataset silently, its enrolments and events with it, and an import in which the patients
  recorded attributes, but none of the selected ones, failed. Under `include_patient = "pseudo"` the validation pass
  selects only the attributes it reads — the multiple-birth flag, the number of infants, the birth
  weight and the gestational age — so an import without any of them failed, and a patient without
  any of them left before rule 57 could report it.
* `get_benchmark_data()` without any dataset aborts with class `neoipcr_no_benchmark_datasets`,
  where it failed with "subscript out of bounds".
* `include_trials` shows the NeoIPC trials the imported departments take part in, the organisation
  unit groups of the group set `NEOIPC_TRIALS`: `metadata$trials` lists them — by `trial_key`, and
  under `"full"` with their code and display names — and `metadata$departmentTrials` links each
  department to its trials by `department_key` and `trial_key` when the departments are included.
  With them, the trials of departments that leave the dataset are dropped; without them, the trials
  of every department the import read are listed. It defaults to `"no"`, since a trial with few
  departments narrows down which department a pseudonymized key stands for.
* `trial_keys` is now `trial_filter`, beside `department_filter` and `country_filter`, and selects
  again: the import keeps the departments that take part in at least one of the named trials, with
  their patients, enrolments and events, and sends its tracker requests to those departments alone.
  It had stopped narrowing anything. The codes are matched exactly rather than as case-insensitive
  patterns, and a code the instance has no trial for aborts with class `neoipcr_unknown_trial`, where
  an instance without the trials group set failed with "argument is of length zero". The trials
  themselves reach `metadata` only with `include_trials`, where `trial_keys` used to add them. In
  reference data the filter is carried as the marker `"applied"`, as `department_filter` is, since
  every user can read which departments a trial has.

# neoipcr 0.0.0.9005

* Twelve rules extend the validation pass to protocol constraints the partner team can see and
  correct in Tracker Capture, each recorded on the form that shows it. On the admission form:
  rule 45 an infant transferred or readmitted after the day of birth admitted beyond day of life 120,
  the last eligible day; rule 46 such an infant whose day of life at admission is missing or below 2;
  rule 47 a later enrolment of the patient typed as an admission from the delivery room or on the day
  of birth. On the enrolment: rule 48 one dated on or after the patient's recorded death. On the
  infection forms: rule 49 the same infection type recorded again within 14 days, across the
  patient's enrolments; rule 50 a device-associated sepsis or pneumonia on an enrolment whose
  completed surveillance-end form counts no day of that device; rule 55 a secondary-BSI item that
  disagrees with the secondary-BSI organisms (Yes without one on any form, organisms under another
  answer on a NEC or pneumonia form). On the surveillance-end form: rule 51 a cumulative count above
  the patient days, one finding per count, the invasive and non-invasive ventilation days bounded
  together as well as apart, since a day counts as one or the other; rules 52 to 54 the antibiotic
  substance slots — a substance without its days or days without a substance, a substance's days
  above the antibiotic or patient days, the same substance in two slots — each finding naming the
  substance as the form shows it. On the patient record: rule 56 fewer than two infants at a recorded
  multiple birth. The context fields of each are listed on `validate()`. An SSI dated after the
  patient's recorded death is caught by no rule; whether a secondary-BSI organism was identified at
  the primary site is not checked until the package reads its pathogen identities from the canonical
  catalogue.
* Rule 45 is an eligibility rule, and the import's pass leaves it out when `include_ineligible_patients`
  is set, since it would remove exactly the late admissions that option keeps; it acts where
  `validate()` runs on such a dataset. The import's eligibility filter now admits day of life 120, the
  last eligible day under the protocol's examples table, where it admitted day 119 at most.
* An empty `patient_columns`, the default, selects every patient column, as documented; it selected
  none. The patient tibble gains the multiple-birth flag (`multiple_birth`, the `patient_columns`
  key of the same name), and the validation pass reads it and the number of infants whatever the
  selection, then narrows the patients back to the selection, so the dataset holds only what was
  requested; a later `validate()` on a dataset without them skips rule 56. The eligibility and range
  filters likewise compare the birth weight and the total gestation days whatever the selection,
  where a selection without them failed the import.

# neoipcr 0.0.0.9004

* The surveillance-end date filter (`surveillance_end_from`, `surveillance_end_to`) selects the
  enrolments whose surveillance ended in the window and leaves the others out with their forms, before
  the validation pass, as records outside the period rather than invalid ones. It used to drop the end
  forms dated outside the window and keep their enrolments, so the pass then met every out-of-period
  enrolment without its end form: it removed those patients under rule 25, counted them as invalid in
  `validationSummary`, and removed a patient's stays inside the period as well whenever another stay of
  the patient ended outside it. With either bound set, an enrolment without a surveillance-end form —
  an active one among them — is left out, since a stay that has not ended has not ended in any window;
  a consumer that wants the open stays sets no period, and rule 43 no longer stands aside under the
  filter. An overlap between a stay in the period and one that ended
  outside it (rule 17) is a finding the pass no longer sees under a period, the other stay being gone
  before it runs.

# neoipcr 0.0.0.9003

* Two rules question an enrolment left open long after its admission: rule 43 an active enrolment
  without a surveillance-end form, rule 44 one whose surveillance-end form is not completed, both once
  the enrolment date lies more than 120 days before the date the data was read — the calendar day of
  the DHIS2 server's own clock, which the import now records on `metadata$system$server_date` beside
  the instant on `metadata$system$date`, or the new `as_of` argument of `validate()`. A stay that
  long is exceptional, so such a record is most often one nobody closed once the infant left; the infant
  may still be admitted, in which case the finding is to be ignored, and an exception record keeps the
  enrolment out of the findings while the stay lasts. A completed-only import carries no active
  enrolments, so the import's own pass is unchanged; an import that requests active enrolments with the
  pass on now removes a patient whose enrolment these rules question, a genuine long stay included,
  unless an exception record names it. An import that requests the enrolments that are not completed
  but only the completed events holds no end form that is not completed, and one that filters the
  surveillance-end dates holds none outside its window, so on either a missing form and one the dataset
  does not hold look alike: rule 43 is skipped on such a dataset, and an import of that shape with the
  pass on refuses. A dataset without a server date refuses a `validate()` whose selection holds either rule,
  the default selection included; a selection without them still runs. The rules now number 43.
* An exception record for an enrolment-level rule that compares a form — rules 3 and 5 the admission
  form, 2, 4, 6, 18, 21 and 44 the surveillance-end form — may name that form's type and date, as a reader
  of the Validation Report writes it from the form the finding is shown on, or leave them empty; both
  exempt the enrolment. A record naming any other form is still refused, as is one naming an event for
  a rule that carries none. `resolve_validation_exceptions()` carries the form's event key on such a
  record.

# neoipcr 0.0.0.9002

* A dataset carries the validation pass's findings in `validationResults` and their counts in
  `validationSummary`: per rule, the distinct records the import removed and the ones the exception
  list exempted from the rule, at the rule's record kind, and a totals row per record kind counting
  the records the findings concern — the `patients` row is the number of patients the pass removed.
  Both slots exist on every dataset and are empty when the pass does not run.
  `calculate_department_data()` and `calculate_reference_data()` carry the summary and refuse a
  dataset without it, and `get_benchmark_data()` carries each dataset's summary under its name beside
  its metadata, so a report can state what its data rests on.
* A calculated dataset's options are fit to leave the package: an exception list is replaced by the
  marker `"exception_list_applied"`, and reference data replaces its department filter by `"applied"`,
  since the list carries patient ids and enrolment dates and the filter names the departments behind
  the reference values. Both calculation functions assert that the copy they emit holds no data frame;
  `calculate_reference_data()` also asserts that its copy names no department. The `redact` argument
  of `calculate_reference_data()` is gone with the replacement it switched.
* The rule registry declares the context fields each rule records, `validation_rule_context_fields()`
  exports them, and `validate()` refuses a finding whose fields differ from the declaration, so a
  consumer's templates are checked against the package rather than against a copied table.
* Rule 16 is removed. It reported a surgical site infection form dated outside the time frame of its
  enrolment, but a surgical site infection is attributed to its procedure's follow-up period, which may
  run past the discharge and into a readmission — an infection date on or before the admission of the
  enrolment it is recorded in, or after that enrolment's surveillance end, is legitimate as long as a
  recorded procedure covers it, which rule 19 checks across a patient's enrolments. The rule ids now
  run from 1 to 42 with a gap at 16; an exception list naming rule 16 is refused as naming an unknown
  rule.
* `validate()` runs every one of the 41 validation rules, ported from the Validation Report's
  implementation, which had been the only complete one. Rules 19, 20, 21, 27, 28, 30–37 and
  39–42 were placeholders that flagged nothing; rules 22–24 read a code list from a file the
  package cannot rely on and now check the ICHI code grammar with `is_valid_ichi_code()`; rule 17
  now enters an enrolment without a surveillance-end event into the overlap comparison as under
  surveillance on its enrolment date, so it is found when that day falls inside another enrolment's
  period or coincides with another open enrolment's start; rule 19 counts the procedure date as day
  1 of the follow-up window, as the protocol does, so an infection on the procedure day is inside
  the window and one 30 (or 90) days later is the first outside it, where the report's rule had
  started the window the day after the procedure, it reads an implant flag that was not
  recorded as no implant, and it places an infection whose type was not recorded by the windows
  its implant flag allows rather than outside every window; and rules 7–11 flag an open infection or
  surgery form whenever the enrolment *or* its surveillance-end form is completed, keyed on the
  form's event. Every rule is exempted through the key its finding is recorded on.
* `validate()` returns no prose. A finding's `context` is a one-row tibble of the values the rule
  compared, named as the "Context fields" section of `?validate` lists them; the sentence a reader
  sees belongs to the document that renders the finding, where it is written and translated. The
  rule descriptions the package carried as unused message-catalogue entries are gone with the
  formatters that held them.
* `validate()` accepts the exception list in the form a user writes it as well as in key form, and
  aborts on a rule id it does not know instead of running nothing. New exports:
  `validation_rule_ids()`; `read_validation_exceptions()`, the CSV reader with the shape checks
  `import_dhis2()` applies to `include_invalid_patients`; and `resolve_validation_exceptions()`,
  the mapping of a list onto a dataset's keys, which also works on a returned dataset. A record is
  written at the level of the rule it names (the patient alone, the enrolment, or an event of a
  type the rule concerns) and is refused otherwise; it resolves as a whole — one whose enrolment
  or event is not in the dataset exempts nothing — and is matched within its department whenever
  the dataset carries the department codes. A `DEPARTMENT_CODE` column left empty throughout, the
  single-department list in the six-column shape, counts as absent.
* A removed patient's free-text pathogen names no longer survive in `unknownPathogenNames`: the
  post-import cascade prunes them with the findings they belong to, whether the patient was removed
  by the validation pass or by a filter.
* `validate()` names the selected rules it could not run, for want of a column the dataset lacks, in
  the result's `rules_skipped` attribute, so a consumer stating which rules a result rests on can
  tell a rule that found nothing from one that never ran.
* `import_dhis2()` refuses an instance that does not carry exactly one NeoIPC Patient tracked-entity
  type, naming whether it is missing or duplicated. An import of the unenrolled patients requests by
  that type; without it the request carried neither program nor type, which DHIS2 refuses with a
  message that names neither the option nor the missing type.
* `include_invalid_patients = TRUE` now keeps the enrolments without an admission form in the returned
  dataset. The orphan removal that follows an import dropped them as a dataset invariant before a
  `validate()` on the returned dataset could report them under rule 26, so a consumer that skips the
  pass in order to list the records it would remove never saw those; the invariant still holds for
  every import that runs the pass.
* `include_unenrolled_patients = TRUE` now keeps the patients with no enrolment in the returned
  dataset when enrollments are imported as well: the orphan removal that follows an import leaves them
  in place, where it used to prune them with the enrollments they never had, so a `validate()` on such
  a dataset can flag them under rule 1. Only the patients that arrive without an enrolment are kept —
  one that loses its enrolments to a filter is pruned as before — and they reach the dataset only
  where the validation pass leaves them, with `include_invalid_patients = TRUE` or an exception naming
  them under rule 1. Without the option the removal is unchanged.
* An instance on which no organisation unit carries a custom-attribute value imports as no values. It
  used to fail the import: widening a response in which every org unit serializes an empty array
  delivers the column as logical `NA` rather than as a list, and the reader took that for one value
  per org unit with nothing to read.
* `import_dhis2()` reads the custom attributes an instance sets on its organisation units. The new
  `include_custom_attributes` option of `dhis2_dataset_options()` names the entities whose values to
  import (`"departments"`, `"hospitals"`); their values land typed by the attribute's DHIS2 value type
  in `metadata$departmentAttributeValues` / `metadata$hospitalAttributeValues`, with the definitions in
  `metadata$orgUnitAttributes`. Departments flagged by the `IsTestunit` attribute are fetched on every
  import through a narrowed request and now count as test units alongside `TEST_UNITS` group
  membership.
* New export `get_cumulative_incidence_table()`: the share of patients (or admissions) admitted to a
  department within a calendar window who acquired an infection within that same window, with a
  Wilson interval; the default outcome is the severe-infection composite (primary sepsis/BSI plus
  pneumonia).
* `validate()` is exported, so the records the import would remove can be listed with the rule that
  flags them.
* `gestational_age_to` now covers the whole completed week it names: `31` keeps 31+0 through 31+6,
  where it used to stop at 31+0. Reference data serialized with an upper bound before this change
  describes a cohort six days narrower than an import with the same nominal bound yields now, and a
  consumer that matches reference data to a report by that nominal bound compares the two as equal;
  such reference data needs regenerating before it is compared.
* The validation pass is skipped whenever no patients are imported (`include_patient = "no"`),
  since it is patient-anchored and has nothing to remove; a metadata-only import, which used to
  trip the pass's preconditions and the eligibility filter's look for admission data, now completes.
  An import that asks for validated patients without the full enrollments and events to check them
  against aborts before the first request, naming both ways out (import both with `"full"`, or
  `include_invalid_patients = TRUE`); `validate()` requires the same. An exception list passed as
  `include_invalid_patients` is checked for its record columns before the first request as well.

# neoipcr 0.0.0.9001

* `import_dhis2()` reads DHIS2 2.40 and 2.41 through one org-unit request dialect per version line,
  and reads `/me` `lastLogin` whether it is nested under `userCredentials` or absent. An offline
  compatibility matrix drives the whole import pipeline against synthetic fixtures for every version
  line, with a mock dispatcher that aborts on any unmocked request.
* New export `neoipcr_supported_versions()` names the DHIS2 releases verified against a live server
  (2.40.12.0 and 2.41.9.0) and the supported metadata-package range; `import_dhis2()` warns when the
  server's major.minor line is not among them.
* `dhis2_connection_options()` no longer defaults to any deployment's host: it requires an explicit
  `hostname` or the `NEOIPC_DHIS2_HOST` environment variable and aborts with an actionable message
  otherwise.
* Program stages resolve by their authored `NEOIPC_STG_*` code rather than by display name; an
  instance whose stages carry no code falls back to the name, as a marked compatibility path.
* `get_antibiotic_utilisation_table()` is renamed `get_antibiotic_utilization_table()`, and the
  `antibiotic_utilization_table` slot of the report and reference datasets with it. The procedure
  category code `to_be_categorised` is now `to_be_categorized`; datasets serialized under the old
  code still render its label.
* The reference-report distribution figures drop missing birth weights and gestational ages instead
  of aborting `calculate_reference_data()`, and validation rule 18 flags a missing `patient_days`.
* The `patients` schema carries the `isTest` column, as `events` and `enrollments` already do.
* `write_json()` and the `.pot` writer emit LF on every platform. The package declares its text-file
  contract — LF, UTF-8, no BOM — in `.gitattributes` and `.editorconfig` and checks it in CI.
* The GitHub Release body for a tag is this file's section for that version, and a pull-request
  check requires a non-empty section for DESCRIPTION's version.
* The copyright holder is The NeoIPC Project Consortium across DESCRIPTION, the licence files and
  the message catalogues.

# neoipcr 0.0.0.9000

First dev-snapshot tag.

* The package is pre-alpha. The first CRAN release is planned as `0.1.0`; until then it carries the
  `.9000` development suffix, and `0.1.0` stays reserved for that release rather than being spent on
  a snapshot.
* Immutable dev-snapshot tags (`v0.0.0.9000`, `v0.0.0.9001`, …) mark the commits the NeoIPC reporting
  container pins, so a built image records exactly which neoipcr snapshot it shipped.
