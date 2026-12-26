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

* Both calculated datasets now carry `n_patients_without_birth_weight`, the number of patient records
  without a recorded birth weight, which fall in no birth-weight class; `get_benchmark_data()` joins it
  like the other counts, and gives none for a dataset stored without it. A dataset over a birth-weight
  class or gestational-age range has no such slot: a class holds no such record by its bounds, and beside
  a range's number of patient records the count would give away the size of a birth-weight figure that the
  range withholds. For the same reason, `withhold_cells()` withholds the count with that figure.
* `dhis2_dataset_options()` now refuses a surveillance-end bound that is
  neither a date holding a whole day, a string written as YYYY-MM-DD, nor
  `NULL`: a missing bound filtered every enrolment out and a longer one
  recycled the comparison, both without an error, `as.Date()` reads several
  other written forms into wrong dates just as quietly, and a `Date` holding
  a part of a day prints one date but is compared as another, so that
  `surveillance_end_from` loses the day it names. Such bounds are now refused
  where they are read, by an error naming the argument with class
  `neoipcr_invalid_surveillance_end_options`, and so are the forms that were
  read rightly, a date-time or `2026/01/01` among them; dates holding a whole
  day, YYYY-MM-DD strings, and `NULL` behave as they did. A
  `surveillance_end_from` after its `surveillance_end_to`, which gave an empty
  dataset without a word, is refused with the same class.
* A malformed `table_contributors` slot is now refused on read, as a malformed
  withheld index already is. The reporting-dataset check and the write-time
  backstop reach a withheld mark's contributors entry through the slot's `table`
  column, so a slot that lost that column, or rows whose table names were lost,
  read as one holding no entries at all and let a mark pass with its entry
  unchecked while the entry's number stood. A non-empty slot that is not the
  data frame the package writes, whose columns `table`, `abr`, or `row` hold codes
  instead of names, or that holds a row naming no table, now aborts with class
  `neoipcr_malformed_contributors_slot` in `withhold_cells()`, at the
  reporting-dataset check, at `write_json()`, and in `get_benchmark_data()`,
  marked or not; the withheld index reader now refuses codes in its naming
  columns the same way, with class `neoipcr_malformed_withheld_index`. A dataset
  holding no slot — a file saved before it existed — reads as it always did, and
  so does one whose slot has no rows, which `get_benchmark_data()` stopped on
  where it was an empty list.
* The new rule 74, a warning the validation pass keeps the patient for, flags each day count that a
  completed surveillance-end form leaves blank among the eight the usage tables read: CVC, PVC, INV,
  NIV, antibiotic, human milk, probiotic, and kangaroo care days. The form makes them compulsory, so a
  blank stands only on a form imported through the API or completed before the form asked for the
  count, and rule 51, which compares the counts with the patient days, passes over it. The finding
  names the count (`count`), one finding per blank count, so that the Validation Report can ask the
  team to complete the form. A stated 0 is a count and is not flagged.
* Validation rule 18 now flags a completed surveillance-end form that stores no value at all, whose
  patient days are missing like those of a form that leaves only them blank. Such a form, which only
  an import through the API can leave, passed the rule before, so its stay stood in the dataset
  without patient days; the validation pass now removes its patient. A form not yet completed that
  stores no value stays no finding.
* `import_dhis2()` validates an import at the pseudonymized enrolment and event tiers, where it
  used to refuse one (`neoipcr_validation_needs_facts`). The validation pass reads the enrolments and
  events at the full tier for its own judgment, whatever tiers are asked for, and the dataset
  returns only what those tiers carry. So a pseudonymized import removes the records that the full
  import of the same records removes, and `calculate_department_data()` and
  `calculate_reference_data()` give the same figures over both, given `birth_weight` and
  `gestational_age` in `patient_columns` where the patients are pseudonymized too, since both
  calculations read them. Its `validationResults` hold every finding, with `NA` for a context value
  that comes from a column the tier leaves out: the slot of an infectious agent or a substance
  (`index` of rules 20 and 52 to 54, `index_other` of rule 54) and the free-text name of an
  infectious agent (`name` of rule 20). They hold the free text `procedure_description` as in a full
  import, for the procedures of a stay outside the reporting period and of a removed patient too,
  which `surgeryData` lacks. `validate()` still needs a dataset at the full enrolment and event
  tiers. An import that leaves the enrolments or the events out altogether (`"no"`) cannot be
  validated and is refused before its first request as before.
* Where `include_incomplete` names the enrolments without the events and the dataset would hold an
  active enrolment, the validation pass refuses the import after its requests
  (`neoipcr_validation_rule_skipped`). The refusal now names the option to change,
  `include_incomplete`.
* `reconciliationLog` names only records that the returned dataset holds. It also named those that the
  import repaired and then left out: records outside the reporting period, enrolments that are not
  completed and were not asked for, and the records of removed patients. No count changes, since both
  the `reconciliationSummary` and an edition's recount of it counted the held records alone.
* The test-unit marker `isTest` now rides the `patients`, `enrollments`, and `events` tables at
  every tier, the pseudonymized one included, whenever `include_test_data` is set — a unit's test
  status names no patient — so a pseudonymized dataset can still tell test records apart and drop
  them. Tables that reach those parents through their key (the per-event-type data, the findings,
  substance days, and the notes) inherit the marker there instead of carrying it directly, so
  `enrollment_notes` of an import at the pseudonymized enrolment tier with `include_test_data =
  TRUE` no longer has an `isTest` column of its own, which held `NA` for every note.
  The marker now rests on the test units themselves — membership in the `TEST_UNITS` org-unit
  group of the whole instance or the `IsTestunit` attribute of a department within the
  account's capture units — and answers `TRUE` or `FALSE` for every kept record: a kept
  record that stands at a unit outside the departments the import reads (at one that a
  `department_filter` leaves out, or at one that is no department — an enrolment at such
  a unit is kept only where no department key is asked for, as ever) has the marker of
  its own unit, where it held `NA`, and a unit in neither source reads `FALSE`.
  `assert_data_protection()` now refuses an import whose kept fact table lost the marker
  or holds an `NA` in it.
* `import_dhis2()` reads an instance whose org-unit group `TEST_UNITS` has no member. It stopped with
  an error on a missing column `id`, whatever `include_test_data` said.
* `dhis2_dataset_options()` now refuses `include_deleted = TRUE` wherever a
  kept entity sits at the pseudonymized tier, and the two surgery-table
  builders now check the tiers they read at their entry. A pseudonymized
  entity carries no `deleted` column, so its deleted records could only stand
  as live ones; asking for them is now refused at the option build with
  `neoipcr_unmet_import_options`, naming the entity and the two ways out. A
  surgery-table builder given an import below the pseudonymized tier of the
  patients, events, enrolments, or departments it reads is now refused at the
  entry, naming the option, instead of failing deep in its denominator join.
* Rule 56's `siblings`, the number of infants the finding records, is `NA` in the import's
  `validationResults` wherever the returned patients do not carry it, which is wherever
  `patient_columns` does not select `"siblings"`: the validation pass reads the attribute whatever the
  selection, but the dataset now holds only the patient attributes that were asked for, so a result
  that would name a number the dataset does not carry stands `NA`.
* `include_cancelled_enrollments = TRUE` asks for the stays a cancellation ended on its own, and the
  import reads what that ask needs of the other tables: it sends its patient request without the
  completed-program-status narrowing, so a patient held only by a cancelled stay is read rather than
  left out, and it returns no stay still open among the completed and cancelled ones it was asked for,
  whether the validation pass ran or not.
* `patient_columns = "sex"` returns the sex of the patients under `include_patient = "pseudo"` as under
  `"full"`: the pseudonymized tier reads the sex attribute into its wide patient read rather than only
  at the full tier.
* `include_incomplete = "enrollments"` now names the open stays alone: a `CANCELLED` stay no longer
  comes back under it, where a cancelled enrolment once rode in with the open ones. Ask for cancelled
  stays with `include_cancelled_enrollments = TRUE`, which brings them with their events, forms, and
  notes. This is a breaking change for a reader of what an incomplete-enrolments import returns, and
  the pre-alpha package offers no compatibility path for the old, wider reading.
* Every calculation that reads records now refuses a dataset whose stays still carry a stay a cancellation ended, a deleted record, or records whose cancellation or deletion cannot be told, aborting with class `neoipcr_unmet_import_options` and, where a cancelled or a deleted record actually stands, naming `filter_for_calculation()`, the new export that drops the records its `status` or `deleted` columns mark together with the events, forms, and notes keyed to them so the calculations accept the import — a pseudonymized import asked for with `include_deleted = TRUE` carries no `deleted` column, so its deleted records stay and the gate keeps refusing it until a re-import at the full tier. A caller who imported with `include_cancelled_enrollments = TRUE` or a full-tier `include_deleted = TRUE` runs it once before any rate, table, or figure. `validate()` shares the ask and refuses a patient table imported with `include_deleted = TRUE` that carries no `deleted` column, naming the `include_patient` tier that brings it and the `include_deleted` ask. This is a breaking change for a caller who read a calculation straight from such an import: the records a cancellation or a deletion ended once left a result silently and now stop it, and the pre-alpha package offers no compatibility path for the old reading.
* The same gate refuses a dataset that still holds a patient with no stay — the patient `include_unenrolled_patients` keeps for the Validation Report — which the birth-weight and gestational-age case-mix figures once counted while every stay-based figure left it out of the cohort, so the two sides silently disagreed over whom the figures describe. The refusal aborts with the same class and names `filter_for_calculation()`, which now drops these patients too, with what is keyed to that patient alone; a dataset whose options kept these patients but whose enrolments lost the patient link cannot tell them and is refused for a re-import without the option instead. A Validation Report import reaches its `validate()` untouched: rule 1 still reports the patient with no stay there. This is a breaking change for a caller who read a calculation straight from such an import, and the pre-alpha package offers no compatibility path for the old reading.
* `get_secondary_bsi_rates()` now passes through the same gate: the exported counts ran on cancelled stays and on patients without a stay alike, while the secondary-BSI table built from those counts refused both. The gate stands ahead of the cache read, so counts stored earlier cannot answer for a refused dataset.
* `filter_for_calculation()` now recounts `reconciliationSummary` from the `reconciliationLog` the import kept beside the public tables: the import counted its repairs over the records it held, so a repair on a cancelled stay or a patient without a stay stood counted in the dataset that no longer held it. A dataset stored without that log keeps the summary as it came.
* `import_dhis2()` now refuses a tracked-entity read the server cut off at
  its row ceiling: DHIS2 truncates such an unpaged read in silence, and a
  dataset built on one would count fewer patients than the surveillance
  holds. A read answering exactly the ceiling is verified against a one-row
  paged probe over the read's own criteria; where the server counts more
  rows in the scope than the read returned, the import aborts with class
  `neoipcr_tracked_entity_limit_reached`, the server's count beside the
  ceiling it stopped at. A read below the ceiling, one the probe finds
  complete, and an empty read all import as they did, as do imports under a
  ceiling of zero or below, where the server caps nothing, and imports that
  keep no patients (`include_patient = "no"`), where the read leaves the
  dataset nothing it could change. Every way the check cannot finish that
  leaves the read's truncation unsettled — the settings read fails or
  answers no whole number, the verification read fails or answers a body
  that cannot be read — refuses the import
  (`neoipcr_tracked_entity_limit_check_failed`), since a read that may be
  truncated is never imported and a retry settles a failed read or an
  unreadable answer. Only a settled exception lets the import proceed on a
  warning (`neoipcr_tracked_entity_limit_unverified`): the settings read
  answered 403 — which DHIS2 itself does not answer for this setting on the
  supported lines, so it comes from something in front of it or from a
  future build — or the probe came back without a usable total.
* `get_secondary_bsi_rates()`, the counts behind the secondary-BSI table, is now
  exported. It returns one row for each combination of a grouping column (such
  as the stay's department) and infection type, giving the infections of the
  type it counts (an SSI attributed to a procedure outside the dataset left
  out, and one whose form left with its stay counted with the procedure it is
  attributed to), those whose secondary-BSI follow-up was answered Yes or No,
  those with a
  secondary BSI, and the two rates. Called to pool over the dataset, it returns
  all three secondary-BSI types (NEC, pneumonia, and SSI), even one without
  infections, whose counts and rates are then `0` and `NA`. An empty
  `group_cols` is refused with the class `neoipcr_invalid_group_cols`; `NULL`
  is the pooled call.
* An unresolved validation exception record now exempts nothing. Such a
  record — one naming a patient, enrolment or event the dataset does not
  hold — resolves to `NA` keys, and those keys matched every finding whose
  key is likewise `NA` and exempted it in silence; every rule's exception
  anti-join now runs with `na_matches = "never"`, and rule 49 reads its
  exception keys the same way. The contract is documented on
  `read_validation_exceptions()`, and the rules now behave as
  `validation_exception_usage()` has always reported for such a record:
  unmatched, exempting nothing. A dataset built by hand or by a downstream
  tool is where an `NA` key stands: an imported dataset's own record keys are
  row numbers and never `NA`, while an import's exception records can still
   fail to resolve.
* `calculate_reference_data()` gains the `edition` argument: a named list of
  the four range options (`birth_weight_from`, `birth_weight_to`,
  `gestational_age_from`, `gestational_age_to`), each a whole number within
  R's integer range given as an integer, a whole double, or a numeric string,
  or `NULL` for a side that stays unbounded, naming the birth-weight class or
  gestational-age range to report. An edition that bounds at least one side
  recomputes its part over the whole-range import narrowed to its bounds on a
  fresh cache; a malformed `edition` aborts with class
  `neoipcr_invalid_edition`, and so does a bound edition over an import that
  already carries a range bound. The reference calculation now reads
  `birth_weight` and `total_gestation_days` from the patient table on every run,
  so its `include_patient` gate excludes only `"no"` and a pseudonymized import
  serves the calculation through `patient_columns`; it refuses a patient table
  missing either column with class `neoipcr_unmet_import_options` whatever the
  edition. A reference dataset bound to a range, by an edition or by options
  set at the import, stores no `n_infections` (§13.11.2).
* A reference dataset gives its counts of patients, admissions, patient-days,
  infections, patients operated on, and surgical procedures as totals alone
  (API design §13.2). It no longer stores their `pooled_mean`, `q1`, `q2`, and
  `q3` over the departments, which told single departments' sizes, and
  `get_benchmark_data()` leaves these columns of an older reference behind.
* `dhis2_dataset_options()` now refuses range options it cannot bound with:
  each must be `NULL` or a whole number standing at 0 or above and within the
  whole numbers R reads, given as a number or a string naming one, and a
  `from` must never stand above its `to`; equal bounds stand. A character
  `NA`, a string naming no number, and a string that would truncate, such as
  `1000.7`, are refused by name, and the refusals carry the class
  `neoipcr_invalid_range_options`.

* A dataset narrowed by an edition now states whose period it carries: where
  `edition` bounds at least one side, `calculate_reference_data()` records
  `effective_analysis_period_is_whole_range_import` in `metadata` beside the
  effective analysis period, because the narrowed options the result stamps
  are exactly what an import bound at the import carries, and a reader of the
  dataset alone cannot otherwise tell the edition's whole-range period from
  one the part's own narrowing left. A dataset without the record states its
  own span.
* `import_dhis2()` now stores the wide read's SSI attribution as the dataset
  member `ssiAttribution`: one row per completed, dated SSI attributed to a
  procedure, the SSIs recorded on a readmission outside the surveillance period
  among them, so an SSI counts with the procedure it is attributed to even where
  its form left the dataset with its stay (§13.10.1). Conversely, an SSI whose
  form stands on a stay of the period but which the wide read attributes to a
  procedure of an earlier period is attributed to that procedure and left out of
  its own period's event-based figures, so a period's SSI infection counts,
  secondary-BSI rates, cumulative incidences, detection rates, and
  infectious-agent tables can fall below what they were before this change.
  A row holds the attribution, the SSI form's fields the figures read, and the
  flags of the infectious agents its findings named, beside their codes and the
  slot side each stood in; no susceptibility result is stored, so a carried
  finding reads as untested. A row also holds the wide read's shared placement and
  the patient's earliest death date, so a narrowing after the import cannot
  re-derive them differently. A row flagged by a rule that judges the SSI form —
  19 and 49 of the wide pass, its error rules 20, 41, 42, 55, and 61, and, for a
  carried form, the narrow pass's own errors on it — counts in no figure, and
  `from_other_period` marks the rows whose own form stands on a stay the period
   dropped, and `attributed_outside_period` those whose own form is a period event
   but whose attributed procedure stands in an earlier period the dataset does not
   hold and on a stay of that period that survives the pass; an SSI attributed to a
   procedure on a stay that would not survive counts with its own stay instead. A
   carried row counts only where the stay its form stands on would
  itself survive that pass, the eligibility filter and the orphan removal
  included, so an SSI on a stay the surveillance does not admit — an admission
  past the day-of-life window, for one — counts in no period. Every SSI figure —
  the rate and its leaving procedures and present-at-surgery counts, the infection
  counts, the secondary-BSI rates, the cumulative incidences, the detection rates
  per infection type, and the infectious-agent tables — reads the stored rows
  where the dataset carries them, so a period's SSI
  counts no longer depend on where the period begins. Where a dataset narrows
  after the slot is written and drops an SSI's attributed procedure, the stored
  rate leaves that SSI out with the procedure, though it still counts among the
  stay's infections, while the attribution recomputed over what the dataset holds
  re-attributes it to a surviving procedure. A dataset persisted
  before the slot is attributed over the records it holds, as it was.
* `get_ssi_rate_table()` adds the surgical site infection rate of API design
  §13.10 for one dataset, unsuppressed: the SSIs attributed to a row's procedures
  per 100 of the row's surgical procedures, with its gamma interval and the
  wired figure columns of §13.1.2: `effective_value`, the effective count of
  SSIs the flags test; `ci_df`, the degrees of freedom of the row's own design
  effect; `no_interval` and `few_departments`; `sparse_data` for an effective
  count below the dataset's sparse-data threshold, 16 by default; `df_low` and
  `few_patients`; and `n_contributing_patients`, the row's patients with a
  positive denominator.
  It builds the whole row set for the
  dataset — the overall row, its three infection-type depths, and every procedure
  group in fixed order, an empty group at 0 procedures and no rate; a group that
  held a procedure before the exclusions carries the strata it held and the
  procedures in no stratum beneath it. The procedure on the date a surveillance
  end records the patient's death, and the one to which an SSI present at surgery
  is attributed, leave the rate with their SSI; the calculation refuses a dataset
  that still carries a stay a cancellation ended, and a surgery form not yet
  completed stands in no cell, as the attribution reads only the completed forms.
  The SSIs present at surgery that leave the rate with their procedure stand in
  `n_present_at_surgery`, the pair a death-date procedure takes included whatever
  its codes; an SSI not present at surgery that leaves with its procedure, and a
  procedure that leaves with no SSI, stand in no column. The interval rests on
  the design effect of the row's SSIs clustering in the patients with a positive
  denominator of the row, falling back to a design effect of 1. The table reads
  an import whose patient, enrolment, event, and department tiers are each not
  `"no"`: the events table's own columns, the stay's department, the stay
  `status` that drops a cancelled stay from the denominator, and the patient key
  the rows cluster on all reach its cells at the pseudonymized tier as at the
  full one.
* `get_ref_ssi_rate_table()` adds the reference edition of that table: the same
  rows and measures of the whole network, every row intervalled as a pooled
  figure on the CR2 design effect of its counts' clustering in the departments
  — no interval where fewer than five departments contribute to the row or none
  can be estimated (§13.1.4 item 2), its flags following that departments'
  effect while the few-patients flag and the contributing-patient count stand
  at FALSE and NA as in every other reference table — with the
  patient-clustering design effect
  a department's own figure takes added in `design_effect`
  (§13.1.4 item 4): `NA` wherever that estimate does not stand — a row
  holds no procedures, or nothing can be estimated — or the row has fewer than
  12 infections, or these lie in fewer than five departments, or more than half
  of them in one while nothing else tells that they lie in five, the estimated
  effect at one decimal, rounded up, elsewhere. The overall row takes the quartiles of the overall rate over the
  departments (API design §13.10.3): `q1` to `q3` of the departments' own
  overall rates per 100 procedures, with their order-statistic intervals
  (§13.1.4 item 1), the departments entering at 5 procedures and §13.1.1's
  display test deciding what shows, `quartile_departments` the number of
  entering departments and every other row standing `NA` in the block. Its
  table carries the class
  `neoipcr_tbl_ssi_ref` stacked on `neoipcr_tbl_ssi`, so consumers can select
  the edition alone while every reader of the rate table's class sees it too.
  An import below one of the tiers its cells read is refused as for the dataset
  edition, naming `get_ref_ssi_rate_table()`. `calculate_reference_data()` now
  carries it as the `ssi_rate_table` slot of the reference dataset.
* `calculate_department_data()` now carries the department's own `ssi_rate_table`
  (§13.10), the surgical site infection rate of one department over the rows and
  measures of the dataset edition and without its `design_effect` column. Each
  row's interval rests on the design effect of its own SSIs clustering in its
  patients; where the call is given a whole-range reference dataset through its
  new `ref` argument, a row keeps that own effect at 8 degrees of freedom or more
  and otherwise takes the reference's, as every table's figures do (below), the
  effect that stands in place of one that the
  reference's §13.10.4 control blanked or that the row's few infections or
  departments left out coming from a pooled row or the row above; without a `ref` it keeps each
  row's own effect or 1. A reference
  dataset whose import bounds birth weight or gestational age is refused, naming
  the bound, as §13.1.4 item 4 needs the design effect the reference stores for a
   row over its whole range. A department dataset that keeps a cancelled stay or a
   deleted record is refused too, naming `calculate_department_data` rather than the
   inner `get_ssi_rate_table()`; the table reads the pseudonymized enrolment tier as
   the full one, and the `status` column that drops a cancelled stay from the
   denominator reaches it there. `get_benchmark_data()`
  carries a single non-reference dataset's table, joined to the reference's on the
  row's public triple when a reference is present, and leaves the table out of a
  comparison across more than one non-reference dataset, where no minimum cell
  would gate it.
* The reference SSI rate table now carries the minimum cell of §13.10.4. A cell
  below the minimum is suppressed: its row stands in the table with every
  measure `NA`, and its coordinates stand recorded in the calculated dataset's
  withheld index. The procedure groups below the minimum are pooled into one
  row of their own — `row_kind` `pooled`, standing ahead of the earliest of
  them, holding the union of their counts and naming them in the order of
  §13.9.2 in the new `pooled_groups` column — intervalled as the pooled figure
  over the departments contributing to those counts; the pooled groups' own
   rows stand blanked with it. A suppressed overall row withholds every row
   beneath it, and a pool that would hold every group with procedures prints no
   row of its own, its members standing withheld. A dataset counting
   procedures on stays that carry no department is now refused
   (`neoipcr_unmapped_departments`), since the rule judges every cell by
   department.
   `get_ssi_rate_table()` prints what it holds: the dataset edition is
   unaffected.
* Where the reference's §13.10.4 control blanks a row's stored effect, or fewer
  than five departments contribute to the row, or its infections, where it has
  any, do not let the effect stand, the department rows of
  `calculate_department_data()` no longer fall back to 1: a
  row whose own name, or the name of the group above it, a pooled row lists in
  `pooled_groups` takes that pooled row's effect — its counts went into the
  pool with the group's — and any other such row the effect of the nearest
  row above it whose own stands — a stratum or remainder that of its group row,
  failing which the overall row's — and what it takes without a reference where
  none of these stands (§13.1.4 item 4). Because that fallback changes what a build answers for a
  reference that holds a row's effect back, the department build's cache key now
  carries the reference table's `pooled_groups`, the rows whose few departments
  or infections hold the effect back, and the coordinates of its withheld rows beside its published effects. The fallback answers any coverage of the
  row's effect in the reference's withheld index — the control's whole-row
  marks and a `withhold_cells()` mark on `design_effect` alike — and the build
  refuses a reference whose stored index is malformed
  (`neoipcr_malformed_withheld_index`) rather than read its rows as not
  withheld.
* The upper bound of a gestational-age range now filters as the day count it is,
  even for an absurd week: the completed week is multiplied by seven in double,
  whose day count never overflows to the `NA` that integer arithmetic produced
  near its ceiling, which emptied the cohort behind an integer-overflow warning.
* A reference dataset now carries, beside its tables, the contributors of
  every pooled table (API design §13.1.6) in a `table_contributors` slot,
  keyed by `table`, `abr`, and `row`: the departments `n_departments` and the
  patients `n_patients` that contribute to a pooled figure — a positive
  denominator in at least one of the rows it pools over, each patient record
  once for the table. Each table keeps one whole-table entry (`abr` and `row`
  `NA`) counting each patient once across its rows, and an entry per row
  besides, counting that row's own contributors: a row whose figure pools over
  the table's whole denominator carries the table's counts under its row id,
  and a row that pools over fewer — a device, an infection type, an SSI rate
  row over the procedures of its own scope, a
  resistance-rate node, a completeness test, a per-agent node over its in-tree
  detections, the usage table's Access-share row over the substance-days or its
  patient-day rows over the day contributors its own entry joins with the
  patients holding substance-days, or a density row of §13.8.5 over its
  leave-out — carries those fewer. The SSI rate table keys
  those row entries by the `row_id` column its rows print, a token built from
  the row's `row_kind`, `level`, and `parent_group`, so the overall row and its
  depths ride on every procedure while each group, stratum, and remainder row
  counts its own. A usage patient-day row, the
  table's mixed-denominator case with no single whole denominator, counts the
  departments and patients of the stays whose form states the row's days, and
  no contributors (`0` departments and `0` patients) only where every stay
  leaves them blank; a device whose every stay states 0 days sums to `0`, not a
  blank, so its row prints `0` and keeps its contributors. The slot names no
  department and neither number lists departments or patients; a
  `withhold_cells()` coordinate blanks an entry's whole pair or, with part
  `n_patients`, the number of patients alone, so a report can state its
  departments while withholding its patients. A whole-row or whole-table mark of
  a pooled table carries to its contributors entries beside the row's figures —
  the table's own entry beside a withheld row goes with it wherever that entry
  states the scope the row divides: the SSI rate table's overall row, and the
  per-agent detection-rate tables' `Total` row, whose contributors are the
  patients that row counts. The §13.8.5 density tables' `Total` rows keep the
  entry, whose count of every patient-day contributor is wider than the row's
  leave-out remainder. So a
  withheld row never leaves an entry of its own scope standing, and a mark that
  leaves one holding a number is refused (`neoipcr_withheld_value`). The
  dataset of a birth-weight class or a gestational-age range keeps the entries
  of the tables it holds alone, and gives their departments without their
  patients where its report withholds its number of patients, or, in the
  device-associated table and for the Access share, the patients exposed to a
  device or to an antibiotic. The SSI
  rate table's cache keys carry a layout token, so a table cached before it
  gained the `row_id` column that keys its row entries is computed again rather
  than answered from the cache without that column. No benchmark joins the
  counts
  into a compared table; `get_benchmark_data()` carries the reference's frame
  unjoined under its name, withheld marks included, and now refuses a dataset
  passed without a name where it carries a withheld index or these
  contributors (`neoipcr_unnamed_benchmark_dataset`), since every reference
  dataset now carries contributors.
* The incidence-density table now carries the sepsis/BSI and the NEC by kind.
  The rows `bsi_recognized`, `bsi_commensal`, and `bsi_clinical` divide the
  sepsis by its blood culture and by the infectious agent its own slots name:
  a common commensal is one the released NeoIPC infectious-agent list flags
  as such, "Not listed" and "Unidentifiable" count as recognized pathogens as
  the list has them, and a positive culture whose infectious agent the list
  cannot classify counts as a recognized pathogen — how many such cultures
  the sepsis row holds the new `n_agent_unclassified` column says, `NA` on
  every other row. The rows `nec_surgical` and `nec_medical` divide the NEC by the
  bowel necrosis, intestinal pneumatosis at surgery, or pneumoperitoneum its
  form notes. The kinds of each type add up to that type's row and take their
  rates and quartiles over the same patient-days as their parent. Both
  calculated datasets carry
  `n_patients_with_severe_infection`, the patients with at least one episode
  of sepsis/BSI or pneumonia counted once each whatever their episodes and
  stays, which `get_benchmark_data()` joins suffixed like the department
  count.
* The reference dataset's birth-weight and gestational-age figures now protect the
  individual infant (§13.11.1). Their density curve is
  computed from birth weights in their 50 g bin and gestational ages in their
  completed week, with a bandwidth of at least one bin, so it no longer peaks at a
  lone infant's exact value; it is stored and drawn only between the two points
  nearest its ends beyond which each tail holds records of at least 3 departments,
  none more than half and those beyond the two largest together at least 10% of the
  largest one's part (§13.10.4), and not at all where no such span remains, since
  individual extremes do not help to compare a department with the reference by eye.
  A reference mark keeps its exact value only where the bin it falls in holds infants
  of at least 3 departments and otherwise prints at its bin, and the axis runs from
  the edges of the outermost bins, never from the exact extremes, which would place
  an infant within half a bin. Both the department's and the reference curve stand
  on one scale, the mass on each grid point: a stored value is the density times the
  grid step, the difference of the two stored `x` next to it, so a report turns a
  value into a count per bin by the department's records times the bin width over
  the grid step, and each curve stands at its true height beside the department's
  counts, its values summing, below one, to the mass of the interval its grid
  points cover. A department computes its curve with a bandwidth of at least one
  bin's, as the reference does, so a run of near-equal records keeps the curve
  within the height of their bars, and records all sharing one value keep it
  visible above that value instead of flattening far below its bar. The version
  of both figures' rate definitions rises to 2: the
  counts came into `location_parameters`, the reference dataset dropped its
  `frequency` piece, and both curves now stand on the mass on their grid
  points, so `get_benchmark_data()` joins neither figure across datasets
  calculated on either side of these changes.
  A department's own figure keeps its curve from exact
  values, its marks at their exact quartiles and its counts per bin, but it too now
  reads gestational age as its completed week and stores, beside its marks, the
  records it reads and those left without the variable, so a thin tail is never read
  as a gap in the data. A record whose only gestational age is a text in the required
  form now counts in the figure as the filter already reads it.
* `calculate_reference_data()` gains an `edition` argument, which takes the published
  edition names — "500–999 g", "1000–1499 g", "24–27 weeks", and "28–31 weeks" — or a
  named list of the range options those names stand for, so a per-class report is asked
  for by name; `NULL`, the default, reports the whole import, an unrecognized name is
  refused naming the four, and a malformed edition is refused whatever its bounds.
* `calculate_department_data()` now refuses an import whose patient table lacks
  `birth_weight` or `total_gestation_days`, as `calculate_reference_data()` does; both
  calculations read the two columns on every run, and the refusal of class
  `neoipcr_unmet_import_options` names the missing columns and the patient attributes whose
  addition to `patient_columns` brings them. Before, the department calculation died
   unclassed on the missing column inside the first denominator read.
* The exported getters that read the denominators directly — `get_usage_density_rate_table()`,
  `get_antibiotic_utilization_table()`, `get_abr_infection_rate_table()`,
  `get_incidence_density_rate_table()`, and `get_dev_ass_incidence_density_rate_table()` — now refuse
  an import whose patient table lacks `birth_weight` or `total_gestation_days` at their own entry,
  naming the function the caller wrote. Before, the refusal surfaced from the internal
   `get_risk_time()` these reach and named it rather than the getter.
* The reference birth-weight and gestational-age figures now take a record whose
  stay carries no department: its value draws the density curve, extends the
  axis, and counts in `n`, and only the department tests of the trim and the
  marks drop it, never counted as a department of its own: the build's counts of
  departments leave such a stay out, while its totals hold the record. The whole reference
  build completes over such stays as long as none of them counts a procedure,
  where it aborted with `neoipcr_department_test_count`; a dataset counting a
  procedure on a stay without a department is refused with
   `neoipcr_unmapped_departments` (§13.10.4).
* The import's validation pass now judges rules 19 and 49, and the attribution warnings 70 to 72, over the patient's
  every stay the import's org units hold:
  where the pass runs, the import fetches the enrolments and events that are not completed before the reporting period
  narrows the dataset, so a follow-up window and the 14 days no longer restart at the period's boundary, and a stay
   outside the period or still open can be the base a repeat is judged from — though rules 19 and 49 and warnings 70
   to 72 judge completed
   forms of stays no cancellation ended wherever they run, a form not yet completed neither counting nor being a base
   and a cancelled stay neither judging nor being judged, in the pass and in a later `validate()` alike, and no other
   rule of the pass judges a cancelled stay or builds on one. What the dataset
   returns is exactly what `include_incomplete`, `include_cancelled_enrollments`,
   and the period select — and a finding is stored and counted
  only where it names a record of the stays the dataset held before the pass removed what its errors flag. An error of
  rules 19, 29, 30, 33, 34, 37, 38, and 49 now removes the infection it flags, with its forms and agents, and keeps the
  patient record, which one early or repeat infection should not condemn; every other error still removes its patient,
  and the summary's `patients` and `enrollments` totals count only findings of the rules that do.
  The reconciliation summary counts what it has always counted — the repairs of records the returned dataset holds —
  so repairs to records that stay when an infection-level removal keeps the patient now count too.
* A surgical site infection is now attributed by date to the most recent surgical procedure whose 30- or 90-day
  window holds it, over every stay of the patient's record. Three new warnings report what that attribution cannot
  settle, and none removes a record: rule 70 where another procedure's window holds the infection beside the one it
  goes to, which the record cannot tell apart, rule 71 where two or more procedures of the most recent date hold it
  together (a rate counts it once, in their group's row where they share a group and otherwise in the overall row
  alone), and rule 72 where a procedure form's window holds the infection yet no eligible procedure receives it —
  the attribution voided by a procedure whose codes no group takes or which carries no code, or only forms holding
  nothing but a needle puncture, a code no group takes, none at all, or a procedure on the date of death holding it. An infection no procedure form's
  window holds stays rule 19's error, which leaves it out of every table; a warning 72's leaves only the
  surgical-site-infection rate, counting wherever else surgical site infections count. An infection recorded as
  present at the surgery on the date of death leaves the rate with its procedure, silent.
* The repeat rule (49) counts its 14 days from the patient's previous infection of the same type that is itself no
  repeat: a failing repeat resets nothing, while an infection another rule leaves out and a repeat an exception keeps
  start the interval. Of two infections of one type on one date, the one without a microbiologically confirmed
  infectious agent fails, and of two alike the one created later — by `infection_rank`, which full-tier datasets now
  carry: the rank the import gives a patient record's infection forms by `createdAt` and by DHIS2 event id, kept
  whatever `include_timestamps` and `include_dhis2_ids` say.
* The exposure rates and the antibiotic use of two datasets now join only where the
  datasets' metadata give every substance the same AWaRe category, and the antibiotic
  use only where they also place every substance in the same ATC group: a calculated
  dataset stamps these 2 tables with a digest of the category and of the group its
  metadata give every substance of the antimicrobial substances option set, a substance
  without a category or without a group included as such
  (`aware_category_digest` and `atc5_group_digest` in `metadata$rate_definitions`), and
  `get_benchmark_data()` lists a table whose digests differ in `not_comparable` like
  every other mismatching stamp. The antibiotic use shows the substances its metadata
  place in no group beneath a last group row, "No ATC group", with that row's
  `atc5_group` missing. The import now refuses metadata that place one substance in 2
  groups of the `WHO_AWARE` or of the `ATC5` option group set, which each classification
  excludes (`neoipcr_metadata_double_group_placement`), so no dataset the import returns
  carries such a placement. A dataset calculated
  before these stamps lacked the columns, and that alone leaves its 2 tables unjoined
  with a stamped dataset's. The package now needs R (>= 4.5).
* A calculated dataset carries a `withheld` index recording the cells the report
  suppresses by their coordinate — their table, part, and row-key column and value,
  never the count behind them — so a consumer is told that a cell was withheld
  rather than that nothing was found for it. The new `withhold_cells()` records a
  coordinate and blanks the cell's measures to `NA`, keeping the columns that place
  the row; a withheld case-mix figure loses the rows of its curve and its bars, whose
  number and `x` values would tell between which birth weights or gestational ages the
  records lie. The dataset check and `write_json()` then refuse a
  dataset whose index marks a cell that still holds a value, so a suppressed count
  cannot leave the package through a stored or serialized dataset. A dataset whose index is of another shape, or holds a row without its cell, table, or part, is refused (class `neoipcr_malformed_withheld_index`) rather than read as marking nothing. `get_benchmark_data()`
  keeps a withheld reference row that stands blanked figureless, so its absent count
  is never read as the zero of a row the reference lacks; a row the SSI cascade
  took reads, on the contrary, as a row the reference never printed, for its counts
  of the other infection types stood at 0 — which is what the join's zeros say. A
  dataset serialized before the slot existed carries no index and is accepted
  without one.
* A withheld SSI cell of the SSI rate table now carries the edition's other SSI
  figures with it (§13.10.4): a table-level or an overall-row mark of
  `ssi_rate_table` through `withhold_cells()` marks and blanks the SSI rows of
  `infectious_agent_detection_rate_per_inf_type_table`, `secondary_bsi_rate_table`,
  and `n_infections` beside it, the `n_infections` row over all infection types,
  and the SSI columns `n_ssi`, `total_ssi`, `pooled_ssi`, `ci_lower_ssi`, and
  `ci_upper_ssi` of both versions of the table of the infectious agents
  detected — beside them the columns over all infection types of those tables,
  the measures `n`, `total`, `pooled`, `ci_lower`, and `ci_upper`, the quartiles
  `q1` to `q3` with their intervals, `quartile_departments`, and `n_total_only`.
  Every row of either version of the table of the infectious agents detected
  whose `n_bsi`, `n_hap`, and `n_nec` all stand recorded at 0 is taken whole:
  once the withheld part is blank nothing tells such a row from one that
  stood on SSI detections alone, and it would state an SSI with that
   infectious agent by standing at all, so its row leaves the detection table
   and the index records the take under no keys and the part `row_removed` —
   naming the taken rows would name the agents the cascade withholds — told
   apart from the caller's row-wide mark, which keeps the rows the cascade
    left standing blanked. The record of each detection table the cascade
    touches stands on every cascade, whether or not a row left, so that its
    presence says nothing of the take: an edition whose withheld SSIs grew
    only agents the other infections grew as well, or none at all, records the
    same index as one whose SSIs grew agents of their own. The check that no
    mark covers a value reads that condition from the standing table: a table
    carrying a keyless `row_removed` record and any row whose three counts all
    stand recorded at 0 is refused (`neoipcr_withheld_value`), a table recorded
    as removed whole is refused wherever any row of it stands, and a keyed
    `row_removed` coordinate is refused outright, as keys on a removal would
    name the taken agents. Whenever the overall cell
    stands
  withheld, the two resistance-rate tables — `infectious_agent_resistance_rate_table`
  and its ontology version — the two antibiotic-resistance infection tables —
  `abr_infection_rate_table` and its ontology version — and
  `resistance_test_rate_table`, the completeness of antimicrobial susceptibility
  testing, go whole: every row leaves each of the five tables and the index
  records each as the removal of the whole table under no keys, taken node or
  not — a category's resistant counts beside the agent's printed detections of
  the other infection types state the SSI the withheld cell hides, and every
  figure of the completeness table counts detections of every infection type —
  which also leaves the taken nodes unnamed in them. The Tested share `tested_n`,
  `tested_total`, `tested_pooled`, `tested_ci_lower`, and `tested_ci_upper` of
  both versions of the resistance-rate table with the block's denominator
  `total`, rate `pooled`, and interval `ci_lower` and `ci_upper`, and every
  figure of the completeness table, are gone with the rows, their coordinates
  covered by the whole-table cells. In a benchmark a row the cascade took reads
  as a row the reference never printed: its other infection types show the
  join's zeros, which like every 0 of a reference have no interval and are true
  of the taken row, because the take removes only a row whose three counts stood
  at 0. Its SSI and all-types columns stand missing, marked on every row alike.
  Neither the figures nor the withheld index tell the taken row apart. A whole-removed
  reference table stays figureless in every row:
  the department's own figures show with no reference figure
  beside them, not with the zeros that the join gives an emptied table. A table the
  edition removes whole counts, for the benchmark, as carried rather than absent,
  so its reference columns join and stand missing instead of the table leaving
  the join. A mark
  of another row, or of one measure of the overall cell, starts no cascade; a
  slot or column the dataset lacks gains no coordinate, and a mark of a
  coordinate the index already covers is absorbed, recording nothing — a row
  the take removed, a table removed whole, and a whole-table mark beside an
  earlier whole-table mark of the same table alike — a keyed mark so absorbed
  warning with the class of a coordinate that names no row, the same words the
  refusal speaks, so the warning cannot tell a mistyped key from a taken row —
  while a repeated full-key
  mark of the overall cell records its coordinate again and starts no second
  cascade. Marking the overall
  cell, or the whole table, over any mark of the infectious-agent tables the
  caller placed before it, whether row-wide, of one measure, or whole-table,
  is refused with class `neoipcr_withheld_order`: the take reads the detection
  tables' counts and the cascade removes the five tables whole, so the overall
  cell is withheld first and the marks on those
  tables go after it. Where the marks leave no figure standing that could
  order the rows of the two infectious-agent detection tables, those rows
  re-read their places from the figures that do stand: a row whose rate no
  longer prints stands after every row that prints one, and the tree re-enters
  itself so that a moved parent carries its children with it and a residual
  row stays last among its siblings. The contributors' frame withholds with
  the overall cell every entry of the two detection tables — the whole-table
  and `Total` entries and the entries of the rows the cascade leaves standing,
  each of which states a part of the edition's microbiologically confirmed
  infections, so an entry of a standing detection row leaves with the table's
  withheld denominator, not because its row is withheld — beside the
  whole-table entries of the per-infection-type and secondary-BSI tables; a
  row the take removes leaves no contributors entry standing for it, so the
  frame counts no contribution that no printed figure rests on.
* The import's validation pass gains 2 department warnings: an event
  recorded under a department other than its stay's (rule 64), and a patient
  whose record sits in a department none of the patient's stays stands under
  (65).
  The counts already answer to the stay's department wherever a record was recorded, so both query the record and
  remove nothing; a rule leaves a record alone where the comparison proves nothing, a recording department left
  empty or a patient whose record sits in one of its stays' departments. An import that validates now needs a
  department tier, `"pseudo"` or `"full"`: rules 64 and 65 read the pair, so `"no"` goes with
  `include_invalid_patients = TRUE` alone.
* Rules 12 to 15 now judge every enrolment that carries an infection or surgery event, whether or not it carries an
  admission event: without one, the enrolment date bounds the window from below and the surveillance-end event bounds
  it from above, so an infection or surgery form dated outside the window is a finding there too, while the admission
  date narrows the lower bound only where the stay carries the admission event. A finding from an enrolment without
  one carries `admOccurredAt` missing among its context's dates. This reaches the import: rules 12 to 15 are errors
  there, and an error removes its patient, so a stay that carries a form dated before its enrolment date without an
  admission date to bound the window can now remove its whole patient from an import that validates, where the same
  form went unjudged before and the patient stayed. A completed stay with no admission event at all already lost its
  patient through rule 26, which this change leaves untouched.
* neoipcr places a surgical procedure in 1 of 8 procedure groups by the site its ICHI codes place it
  at: neurosurgery; cardiac and great-vessel surgery; non-cardiac thoracic surgery; abdominal surgery;
  abdominal wall surgery; inguinal and umbilical hernia repair; head, neck, and upper airway surgery;
  and skin, soft tissue, perineal, and urogenital surgery. They replace the 7 surgical categories, so
  `pro_cat` names a group and the surgery table's rows and the dataset's surgical counts divide by
  group. `get_procedure_group()` is the new export: a procedure given by its main code and its two
  side codes returns as a factor level, with `not_surgery` for a procedure all of whose codes are
  no surgical procedure and `no_group` for one its codes place nowhere. Every code counts,
  whichever was entered as the main one; an approach code gives way to the operation done through
  it; the placement of the recorded codes is the package's own table, and the axes of target,
  action, and means place a valid code entered for the first time. A procedure whose codes no group
  takes, and one holding the pending code `NMR.MK.AB` or `BAA.BA.AD`, leaves the surgery table, the
  dataset's surgical counts, and the SSI rate's denominator until its codes say what was done.
* The surgery table now states its two measures of the infants operated on: the share of the infants
  operated on with its Clopper-Pearson interval, and the operations per infant operated on with its
  gamma interval, each on the effective counts that leave the intervals exact, the second never
  printing a lower limit below one operation. The rate of procedures per 100 patients retires. All
  nine rows stand, the overall row first and the eight procedure groups after it; the reference table
  adds the operating departments' quartiles of the two measures with their order-statistic intervals,
  a department entering the share's quartiles at 5 infants where it operated in the period and the
  operations' at 5 infants operated on. The dataset's surgical counts come of the same measure and
  count an infant operated on whether or not its stay holds an antimicrobial entry. In a benchmark a
  backfilled row reads as a share of 0 over the side's own patients, never as zero operations over a
  known denominator.
* The floor for `dplyr` is 1.2.0. `recode_values()`, which the pretty labels and the import of
  procedure codes call, was introduced in that version, so the floor of 1.1.4 never held; the
  package has always needed the newer one.
* The floor for `testthat` is 3.2.0. `expect_no_error()`, which the tests call, appeared in 3.1.5
  and left experimental in 3.2.0, so the floor of 3.0.0 never held; the suite has always needed the
  newer one.
* The import's validation pass gains 4 surgical warnings: a procedure recorded as wound class I
  although a code of its own group opens a tract (rule 66), a procedure an approach code alone places
  (67), a procedure holding a code no group takes or whose group depends on what was done beside it,
  such as the peritoneum's `KMA.FA.AA` without a shunt code (68), and a procedure carrying one of the
  percutaneous abdominal drainages `KMA.JB.AE` or `PAK.JB.AE`, which a primary drain placed through an
  incision may have been coded as (69).
* The import's validation pass gains an error for the antibiotic substance slots bounded by the patient days: a
  substance recorded in two or more slots of one surveillance-end form whose days add up to more than that form's
  patient days (rule 63). A substance day is an antibiotic day and an antibiotic day a patient day, so the patient
  days bound the sum wherever the antibiotic days do not: on a form whose antibiotic days go unrecorded, and on one
  whose antibiotic days themselves stand above the patient days. A slot alone above the patient days stays rule
  53's, the rule is skipped without the patient days, and rule 54 reports no pair the patient days prove a
  mistake, which is rule 63's.
* Validation rules 12 to 15 now judge the beginning of the enrolment window on a stay without its surveillance-end
  date: an event dated earlier than the enrolment date or the admission event is reported whether or not the stay
  has that date, and an event after the window is judged only where it does. A finding whose stay lacks the
  surveillance-end date keeps all four declared context fields, with `endOccurredAt` left missing.
* A rate over a zero denominator is now `NA_real_` where it was the `Inf` or `NaN` of a division by zero:
  the risk time's per-day rates, the antibiotic utilization table's pooled rate, the surgery table's
  share over 0 patients and its operations over none operated on,
  the incidence-density rates of a department whose stays hold no risk time, the device-associated rates
  over 0 device-days, grouped and ungrouped alike, and the secondary-BSI shares of a type with no infections
  or a department that followed none of its infections up. A department's row of 0 known days over
  patient-days that are known still carries its rate of 0 and its interval. A reference's figure has none at
  a pooled 0, at a share of 100 per cent, where fewer than five departments contribute to it, or where its
  design effect is not estimable; a department's own 0 or full share keeps its interval. In a benchmark, a substance one dataset recorded and the
  other did not is now a rate of 0 over the second dataset's own patient-days, not an empty cell: a
  department's backfilled 0 takes its row's own method on the department's Kish effective number of its
  patients, Clopper-Pearson for a substance and the gamma interval for a group, and a reference's stands
  without one; where that Kish number is absent, the exact Poisson interval over the raw patient-days stands;
  where that dataset has no patient-days of its own, the rate and its bounds stay empty. A side fills whether
  its dataset was passed with a name or not. A backfilled 0 of the antibiotic table's share row reads as a
  genuine zero share: on a department's side its effective value is the department's patients given any
  antibiotic, its degrees of freedom are none (a share counts each patient once), its sparse flag compares
  that count with the threshold, and `few_patients` is FALSE; on a reference's side, which stores neither
  number and no contributing count, it stands without an interval and is flagged sparse. The backfill is
  shared, so the rate of 0 also reaches the usage-density and incidence-density tables. The
  surgery table's zero of the infants
  operated on fills on every side, the unnamed one included, since a zero with a denominator takes
  its row's upper limit on no other condition (§13.1.3): the backfilled row's share stands at 0, it
  states the side's patients as its denominator, and the department side takes Clopper-Pearson's
  upper limit of the 0 where the reference side takes none. The usage-density, incidence-density, and
  surgery tables' rows come in fixed sets, so it fires there only where a dataset lacks a row the other
  has, not for an unrecorded category. In a benchmark, the antibiotic table's `n_any_antibiotic`
  column counts the dataset, not the row: it reads each side's own count in every row of its side, in every
  suffix column of that side with the unmarked one included and the backfilled rows included, and 0 for a side
  whose table holds no row. In a benchmark, a table serialized before the Access share row existed keeps that
  row empty on the side whose table lacks it.
* Events and the form-data tables carry their hierarchy keys as a symmetric pair over the organisation-unit chain:
  the side the record's own organisation unit shows, `event_department_key` with its `event_hospital_key`,
  `event_country_key`, and `event_world_bank_class_key`, beside the stay's side, `enrollment_department_key` and its
  counterparts, replacing the plain `department_key` and its chain those tables held. The import resolves the pair
  before the schema projects the tiers, and the tiers place it on `events` wherever events are present — at both the
  full and the pseudonymized tier — and the form-data tables inherit the pair from their event rather than declaring
  it of their own. Patient records keep their own keys as they are: a patient
  holds no single stay. This is a breaking change for dataset readers: a reader of a stored dataset that joined
  the events or a form-data table on the plain `department_key` finds that column gone, and the pre-alpha package
  offers no migration.
* A department- or trial-scoped import fetches its events through the stays it kept: it reads the scoped enrolments
  first and then asks the events endpoint for their events by enrolment UID, which DHIS2 searches over the importing
  user's accessible units. A form of the department's stay recorded under another organisation unit therefore reaches
  the department's own dataset and counts for the stay's department, where the per-unit event requests had dropped
  it silently; an event recorded beyond the importing user's reach stays out. Country- and access-scoped imports keep
  their per-unit event requests.
* Every rate table's department rows group by `enrollment_department_key`, and `get_infection_counts()` answers
  every grouping column from the side its name names: an `event_` column counts and frames on the events, a plain
  or `enrollment_` column counts each event's own stay side and frames on the enrolments, so a department with stays
  but no infection shows a zero. A dataset stored by an older neoipcr has no pair to calculate over where its import
  tiers materialize the pair: the calculations refuse it and name re-import from a live instance as recomputation's
  remedy rather than recalculating on the old keys — a raw dataset stored before the pair cannot be recalculated, and
  must be imported again when a benchmark spanning the change needs its tables. The refusal of a dataset that lacks
  its validation summary names the same remedy in the same sentence, so the two refusals of an older stored dataset
  read as one rule and the catalogue holds the sentence once.
* `read_token()`, and with it the `token` argument of `dhis2_connection_options()` and the
  `NEOIPC_DHIS2_TOKEN` environment variable, now accepts a DHIS2 personal access token of either
  version by its shape: version 1 (`d2pat_`, 48 characters), which only DHIS2 2.40 and earlier
  issued, and version 2 (`d2p_`, 54 characters), the only version DHIS2 2.41 and later issue. Every
  other string is still refused with the same error, and the shape check also refuses strings the
  prefix-and-length check it replaces used to accept, such as a 48-character `d2pat_` string with a
  `-`, `_`, or a letter among its last 10 characters. The token's checksum stays checked by DHIS2,
  which does so when the token is used, and not by neoipcr.
* The documentation now says what the `storedBy` columns hold: from DHIS2 2.41.9, and on the later
  lines from 2.42.6 and 2.43.1, a record written through the tracker API holds the authenticated
  user's name there, while the legacy APIs that Tracker Capture writes through still store the value
  the client sent, so attribution rests on the `createdBy` and `updatedBy` columns that `include_user`
  adds, of which a patient's attribute values have none.
* `get_patients_exposed_table()` is a new export: one row per exposure factor — central venous
  catheter, peripheral venous catheter, invasive and non-invasive ventilation, any antibiotic,
  human milk, probiotics, and kangaroo care — and measure, giving the share of exposed patients
  and the factor's days over those patients. The share carries the exact Clopper-Pearson interval on
  the effective denominator; a reference's has none where the dataset has no patients, no patient is
  exposed, the share reaches its whole, fewer than five departments contribute, or its design effect is
  not estimable. The mean days carry no interval — their `ci_lower` and `ci_upper` are `NA` — while their
  departments' quartiles carry the order-statistic intervals §13.1.4 gives, as every other row's do.
* Both calculated datasets carry the new `patients_exposed_table` slot with the stamp of its
  rate definitions; datasets calculated before it lack the slot, and `get_benchmark_data()`
  joins the table on `factor` and `measure`, taking the rows of the datasets that hold it.
* neoipcr classifies infectious-agent findings by tables built from a release of the NeoIPC
  infectious-agent list and its reporting classification in the Surveillance-Toolkit, the release
  that `neoipcr_supported_versions()` gives as the new element `infectious_agents`. The tables they
  replace came from a concept table the toolkit does not hold: they gave some of the list's codes to
  other taxa and lacked others, "Unidentifiable" (`Id` 3561) among them, so that a finding with a
  code they lacked dropped out of every infectious-agent table, its Total included. The package
  bundles only the factual extract of the list that the list's licence leaves outside its terms, no
  longer a copy of the whole list, and its README attributes the extract's sources. It no longer
  suggests yaml.
* `get_infectious_agents()` is the package's export over the list: each code with its name and the
  concept it names (`id`, `name`, `concept_id`, `concept_name`), a synonym naming the concept it
  stands for. A code the list lacks returns no row, under a warning of class
  `neoipcr_unknown_infectious_agent_code`, and `ids` that are no codes are refused with an error of
  class `neoipcr_invalid_infectious_agent_ids`. `get_pathogen_taxonomy()` is removed; the lineage and
  the flags it returned stay internal.
* An infection counts as one with an infectious agent only where one of its findings names one, "Not
  listed" (`Id` 0), "Unidentifiable" (`Id` 3561), and a code the infectious-agent list lacks included.
  A slot that holds only a companion value (the source, the "recovered multiple times" item, a
  resistance category, or a free-text name) yields a finding without `pathogen_key`, and such a
  finding no longer makes its infection one with an infectious agent, in any infectious-agent table
  or in the secondary-BSI rate.
* The infectious-agent tables count a slot only where the form asks for it, so that every infection
  a numerator counts is in its denominator: a sepsis form's slots unless it is recorded
  culture-negative; a pneumonia's own slots where its test is positive; an SSI's own slots where its
  culture at any depth is positive, whatever depth its infection type records and whether or not it
  was followed up for a secondary BSI; and the secondary-BSI slots of a NEC, pneumonia, or SSI where
  its follow-up is answered Yes. An infectious agent left in another slot counts in none of them.
* The secondary-BSI rate counts a NEC, pneumonia, or SSI as one with a secondary BSI only where its
  follow-up is answered Yes and one of its secondary-BSI findings names an infectious agent. An
  infectious agent left in the secondary-BSI slots under another answer, which only a validation
  exception or `include_invalid_patients = TRUE` lets through, no longer counts, so the rate is a
  share of the infections followed up by construction.
* `get_infectious_agent_detection_rate_per_inf_type_table()` has a row each for primary sepsis/BSI,
  pneumonia, and SSI, each with two shares: the share tested (`tested_pooled`, with
  `tested_ci_lower` and `tested_ci_upper`), the pneumonias whose microbiological test, and the SSIs
  whose culture at the depth their infection type records, is recorded positive or negative, over
  every infection of the type (`total`); and the share positive (`pooled`), the tested infections
  whose test is positive (for an SSI, at its own depth) with an infectious agent in an own slot
  (`n`), over the tested ones (`tested`). A test recorded "Not tested" or left blank counts as not
  tested. Primary sepsis/BSI has the positive share alone, over every episode, since its form cannot
  tell a blood culture never taken from a negative one; an episode recorded culture-negative counts
  as not positive whatever its slots hold. Secondary-BSI slots count in neither share, and the
  follow-up for a secondary BSI moves neither; the secondary-BSI table gives both. NEC has no row: it
  has no test of its own, and its infectious agents are recorded only for a secondary BSI. Nor does
  any row give all types together, whose share would depend on each department's mix of infection
  types. In the reference table, a department enters a share's quartiles with at least 5 infections
  in its denominator of the share, at 0 where none of them is in its numerator; a share shows them
  where at least 15 departments enter and their median denominator exceeds the number of infections
  in which the pooled share gives 1 infection, and gives the number of departments that enter them,
  shown or not, as `quartile_departments`, and for the share tested as
  `tested_quartile_departments`, beside `tested_q1` to `tested_q3` and their intervals.
* `get_infectious_agent_detection_rate_per_agent_table()` takes its rows from the released NeoIPC
  infectious-agent list and its reporting classification, by the new argument `rows`: `"groups"`,
  the default, over the reporting groups, below a summary block of the bacteria by Gram reaction and
  oxygen requirement, or `"ontology"`, over every level of each infectious agent's path through the
  list from its top-level row, Bacteria, Fungi, Protozoa, or Viruses, to the node at which it is
  recorded, with a residual "n.o.s." (not otherwise specified) row where infectious agents are
  recorded at a node that has nodes beneath it in the full ontology (a species has none, the
  concepts beneath it counting in it), whatever other infectious agents the dataset holds, so that a
  department's rows match those a reference holding it gives it.
  A row's `node_id` stays the same across releases of the list that keep its node: over the full
  ontology it is the node's source and its record there, which for a node whose source is the
  International Committee on Taxonomy of Viruses (ICTV) is the identifier that links its taxon
  across the releases of the ICTV Master Species List rather than its node in one release. Each row
  other than the Total is the share of the confirmed infections with an infectious agent in the
  tree in which one at or beneath the row's node was found, with the engine's interval, so a parent's
  share need not be the sum of its children's; an infectious agent counts once per infection, a
  synonym as its concept, and only in a slot the form asks for. The Total gives the infectious
  agents per 100 confirmed infections, "Not listed", "Unidentifiable", and the codes the list lacks
  included, with the engine's exact gamma interval and their number as `n_total_only`. The columns are
  `level`, `rank`, `node_id`, `parent_id`, `group`, `n`, `total`, `pooled`, `ci_lower`, and
  `ci_upper`, a column of each measure per infection type (`n_bsi`, `total_bsi`, `pooled_bsi`, and
  so on), and in a reference dataset the quartiles with `quartile_departments`, by the rule of the
  per-type table; `taxon` and `.ontology_path` are gone. Both calculation functions carry both
  versions, the ontology version as `infectious_agent_detection_rate_per_agent_ontology_table`.
* The three resistance tables count detections: an infectious agent in an infection, once per
  infection and only in a slot the form asks for, with a result for a resistance category where
  either slot naming it is recorded resistant or not, and resistant where either records it
  resistant; "Not tested" and a blank are no result. Which infectious agents a category applies to
  comes from the released list, so methicillin-resistant *Staphylococcus aureus* (MRSA) covers the
  *S. aureus* complex, *Staphylococcus argenteus* included, and vancomycin-resistant *Enterococcus*
  (VRE) the genus and its species. `get_abr_infection_rate_table()` and
  `get_infectious_agent_resistance_rate_table()` take the argument `rows` of the per-agent table and
  give each resistance category (`abr`) a block of the rows of that version on the paths of the
  infectious agents to which the list applies it, those that lie at or above an infectious agent
  found to which it applies the category or that has a result for it, with the per-agent table's
  `level`, `rank`, `node_id`, `parent_id`, and `group`, a residual row only beneath a node that has
  a node on those paths beneath it; each infection counts once per row. A value recorded for a
  category that cannot apply to its infectious agent counts in the block's rows at or above it as
  any other, and whether a dataset has a row depends only on the infectious agents at or beneath it.
  Both calculation functions carry both versions, as `abr_infection_rate_table` and
  `abr_infection_rate_ontology_table`, and as `infectious_agent_resistance_rate_table` and
  `infectious_agent_resistance_rate_ontology_table`.
* `get_abr_infection_rate_table()` gives densities per 1000 patient-days, every infant being at risk,
  in place of shares of the infections with an infectious agent: per category a Total, the
  infections with any infectious agent recorded resistant, "Not listed", "Unidentifiable", and the
  codes the list lacks included, `n_total_only` giving those of them that no row of the block
  counts, then its rows, with the engine's exact gamma intervals, the patient-days as
  `total`. A department enters a row's quartiles with at least 50 patient-days, at 0
  without the row's infections, unless
  it detected infectious agents of the row's node to which the list applies the category and none
  of them has a result for it, in which case it leaves the row's pooled density, interval, and
  count as well; a Total tests all of the department's detections to which the list applies the
  category. `get_benchmark_data()` gives a dataset a row it lacks at 0 over all its patient-days,
  all its departments entering the row, and a reference dataset's `n_patient_days` gives those with
  at least 50 patient-days, which enter the row's quartiles, as `quartile_departments`.
* `get_organism_resistance_rate_table()` is renamed `get_infectious_agent_resistance_rate_table()`,
  its class `neoipcr_tbl_iarr`, and its slot `infectious_agent_resistance_rate_table`. A row's rate is
  the share of the infections in which an infectious agent of the row's node has a result for the
  category in which one is recorded resistant (`n`, `total`, `pooled`), and beside it the Tested
  share (`tested_n`, `tested_total`, `tested_pooled`, `tested_ci_lower`, `tested_ci_upper`) over the
  infections with an infectious agent of the node to which the list applies the category. A
  department enters a row's quartiles with at least 5 infections with a result.
* `get_risk_time()` takes its denominators over every infant's
  surveillance-end form, not only those whose form holds an antimicrobial-substance entry: a stay
  without one is at risk just the same, and counted in its departments' patient-days and the risk
  factors of the other stays, where it left them and its department's row out. The surgical counts
  read neither these forms nor the entries: an infant operated on counts on a stay whose form is
  missing or holds no entry. The tables read
  through these denominators, the rates of `calculate_department_data()` and
  `calculate_reference_data()` among them, count the stays thus in. A stay without an entry
  contributes no substance-days, its AWaRe columns `a_days`, `w_days`, `r_days`, and `nc_days` at 0, and these
  four columns stand on every stay of a dataset with the event forms imported, entries or none.
* An antimicrobial-substance entry that records no days adds no days: every sum of substance-days,
  per substance, ATC group, and AWaRe category, pooled or per department, counts the days that are
  known, where one entry without days made its total missing and dropped the substance and its group
  from the utilization table or failed the quartiles. A substance without an AWaRe category counts in
  a category of its own, "Not classified" (`nc_days` beside `a_days`, `w_days`, and `r_days`), which
  the risk-density table holds as a row and the substance and category totals name like Access,
  Watch, and Reserve; ungrouped, the category totals always hold a row for each of the four
  categories, at 0 known days where no entry names it, and grouped, a department without
  entries holds none. The risk-density table always holds its Not classified row, reading 0
  where nothing is unclassified.
* The antibiotic utilization table's use rates now stand per 1000 patient-days, as the NeoIPC Core Protocol
  defines them: the days of therapy of the substance, or of the group's substances summed, over the
  patient-days, with a Clopper-Pearson interval for a substance and the exact gamma interval for a group on the
  effective counts of the days clustering in the departments. The quartiles of the rate now carry
  order-statistic intervals.
* Each row of the antibiotic utilization table stands beside the patients receiving its substance or group
  (`n_receiving`), the patients given any antibiotic (`n_any_antibiotic`, the same in every row), the share of
  the patients given any antibiotic who receive it (`pooled_share`, with its Clopper-Pearson interval
  at a design effect of 1 in a department's own table, the reference's dividing the counts by the CR2
  design effect of the patients clustering in the departments and standing empty where that effect is
  not estimable), and the departments' quartiles of that share (`q1_share` to `q3_share`), which a
  department enters with at least 5 of its patients given any antibiotic. The share's figure carries the
  interval engine's measures beside its bounds, under the same suffix — the flags `no_interval_share`,
  `few_departments_share`, `sparse_data_share`, `df_low_share`, and `few_patients_share`, with
  `n_contributing_patients_share`, and in a department's own table `effective_value_share`, the patients given
  any antibiotic (the effective denominator its sparse flag tests), and `ci_df_share` — and its
  quartiles carry order-statistic intervals (`q1_ci_lower_share` to `q3_ci_upper_share`) with their open sides
  (`q1_ci_lower_open_share` to `q3_ci_upper_open_share`), their zero note and department counts
  (`q1_zero_note_share`, `zero_departments_share`, and `entering_departments_share`), and their entering
  count (`quartile_departments_share`).
  A patient receives a substance where an entry records it, whether or not the entry records that substance's days.
* The usage-density table gains the Access share row: the Access substance-days over all substance-days, Not
  classified included, as a per cent with its Clopper-Pearson interval on the effective days, that
  interval of a department's own figure on Kish's effective number of its patients where no design
  effect is estimable and none on a reference's figure there, and the
  departments' quartiles of their shares, with the order-statistic intervals and a department entering with
  at least 50 of its substance-days. No target stands beside it: the World Health Organization's and the
  United Nations General Assembly's targets for the Access share concern antibiotic use in human health as a
  whole, not the care of high-risk neonates.
* Every table that gives department quartiles, the surgery table's quartiles and the
  secondary-BSI table's follow-up quartiles excepted, takes them, their
  intervals, and their gate over the same departments: those whose own denominator of the row is
  positive and reaches the minimum, 50 of a day denominator or 5 of a count denominator, a department
  at a rate of 0 where it holds none of the row's events. The incidence densities gain the
  departments without the type's infections, which no longer leave a row of the table without an
  infection type, and enter them at 0; the device-associated rates leave out the departments without
  days of the device; the antibiotic utilization table takes the departments that used none of a
  substance or group at 0; the risk-density table enters every department with the minimum of its
  patient-days; and the secondary-BSI quartiles stand over each type's followed-up infections, their
  count taken per row. Each of these tables gives the number of departments that enter a row's
  quartiles as `quartile_departments`, whether or not the row shows them. A department below the
  minimum leaves the row's quartiles, its count, and its gate but stays in the pooled rate, and a row
  with fewer than 15 entering departments shows its pooled rate and interval only, since the quartiles
  of a table's rows together can tell the departments' sizes and counts to a reader who is one of
  them, almost exactly with up to 11 departments (API design §13.1.1). The surgery table's quartiles
  and the follow-up quartiles have the same minimum.
* `get_resistance_test_rate_table()` gives, for each category, the share of the detections to which
  the list applies it that have a result, a blank counting as undocumented in the denominator, where
  it counted every slot holding a value of the category and left the blanks out. "Not listed" counts
  in every category, "Unidentifiable" and a code the list lacks in none, and a value recorded for a
  category that the list does not apply to its infectious agent in none. The conditional rows hold
  only the detections recorded resistant to third-generation cephalosporins (3GCR), and for colistin
  also to carbapenems, where they counted a blank as resistant. The table gives each row's
  denominator as `total` and the number of departments that enter its quartiles, those with at least
  5 detections in its denominator.
* `get_secondary_bsi_rate_table()` shows beside each rate the share of the type's infections
  followed up for a secondary BSI (`followup_pooled`), with its counts (`followup_n`, the infections
  followed up, answered Yes or No; `total_n`, all infections of the type), and the reference table
  the quartiles of the departments' shares (`followup_q1`, `followup_q2`, `followup_q3`) over the
  departments with at least 5 infections of the type, `NA` with fewer than 15 such departments.
* `calculate_department_data()` and `calculate_reference_data()` take a dataset imported at the
  pseudonymized tier: they require `include_department`, `include_patient`, `include_enrollment`, and
  `include_event` each not `"no"`, and under `include_event = "pseudo"` the findings carry the
  infectious-agent `pathogen_key` and `secondary_bsi` the infectious-agent figures need, so a
  pseudonymized dataset now computes them. A dataset below any of these tiers is refused with an error
  of class `neoipcr_unmet_import_options`.
* `calculate_department_data()` and `calculate_reference_data()` stamp each table of the dataset
  they return with the version of the definitions of its rates, in `metadata$rate_definitions`
  (`table`, `version`), beside the digests of what the table reads from the bundled infectious-agent
  list, and no other: the common-commensal flags for the incidence densities
  (`common_commensal_digest`); the concept each code names, by which an infectious agent counts once
  per infection, for the tables whose rows are infectious agents and the completeness of
  antimicrobial susceptibility testing (`concept_mapping_digest`); the tree of the version a table
  whose rows are infectious agents is laid out over (`groups_tree_digest` or `ontology_tree_digest`)
  and the `layout` of its rows; and to which infectious agents each resistance category applies, for
  the tables of the resistance categories (`applicability_digest`). A release of the list that
  changes only the full ontology thus leaves the tables over the reporting groups comparable, and
  one that changes only the concept a code names makes the tables that count by it incomparable.
  `metadata$infectious_agent_tables` names the list's release (`version`, `commit`) and the layout,
  and `metadata$neoipcr_version` the package version. Both warn once, with the class
  `neoipcr_unknown_infectious_agent_code` and the codes in its field `codes`, where the findings hold
  codes the list lacks.
* `get_benchmark_data()` joins a table only across datasets whose stamps of it match. A dataset
  whose stamps of a table differ from those of the first dataset that holds it is not joined into
  the table: the table keeps the rows of the datasets joined, the table and dataset are listed in
  the new element `not_comparable`, and a warning of class `neoipcr_tables_not_comparable` is
  raised; a figure takes none of that dataset's rows, and any other table leaves that dataset's
  columns empty. A stamp that a dataset lacks, such as one a later version adds, counts as missing
  there, so that only the tables whose stamp in the other dataset has a value in it are not joined.
  A dataset calculated before the stamps existed counts as calculated under other definitions for
  every table. The tables whose rows are infectious agents are joined on `node_id`, within `abr`
  where they have one, and take the order of the reference: the first reference dataset joined
  into the table, or else the first dataset that holds it. So departments benchmarked against each
  other take the order of the first one that holds the table, and a department passed before a
  reference whose table is not joined keeps its own. The benchmark holds the rows of every dataset
  in the reference's order, the summary block above the tree, and any other row the reference
  lacks after its siblings, in its order in the joined table, but before a residual "n.o.s." row,
  which stays last among its node's children; a dataset without a row has it at 0 over its own
  denominator of the row. The joined table holds the rows of the datasets in the order in which
  they are passed, the first dataset's first, each later one adding the rows the earlier ones
  lack. A summary row is one whose `node_id` names an attribute of the bundled classification
  before its `|`, whatever its value, and the summary rows are laid out attribute by attribute in
  the reference's order of the attributes and their values, which the benchmark takes from the
  reference's summary rows of every block of the table, each block holding them in the order of
  the release of the list the reference was calculated from, whether or not the bundled
  classification holds their values. Where the blocks leave that order open, as for two attributes,
  or two values, that the blocks order neither directly nor through others, the bundled
  classification decides it as far as the blocks allow: place by place, of the attributes or values
  the blocks let come next, the first in its order, a value it lacks after those it holds, and two
  values it lacks in the order in which the reference's table first shows them. An attribute of
  which the reference holds no row in the table comes directly after the last of the reference's
  attributes that the bundled classification orders before it, or first, several such attributes in
  the bundled classification's order; a value the reference holds nowhere in the table directly
  after the reference's value of its attribute that the reference places last among those the
  bundled classification orders before it, or else directly before the reference's first value of
  its attribute, and last in its attribute's run where the bundled classification lacks it; and
  rows that share a place in the bundled classification's order, those whose value it lacks in
  their order in the joined table. So the attributes, and the values that the reference holds in
  the table or the bundled classification holds, follow one order in every block, while the values
  that neither holds follow, in each block, their order in the joined table, which can differ
  between blocks. A summary row of an attribute the bundled classification lacks, which only a
  dataset calculated by another version of neoipcr can hold, is placed as a top-level row of the
  tree. Where a dataset calculated before the stamps holds a table whose rows are infectious
  agents first or alone, the table keeps its rows as they are, that dataset's resistance rates per
  infectious agent, held as `organism_resistance_rate_table`, counting as its
  `infectious_agent_resistance_rate_table`.
* A table builder given a calculated dataset that lacks its table, one calculated before the table
  existed, refuses it with an error of class `neoipcr_table_not_in_dataset`.
* Every stored reference dataset must be calculated again with this version, and so must every
  stored department dataset that is to be benchmarked: its infectious-agent tables count otherwise
  than the rules above, its tables lack the ontology versions and the renamed slot, and, without the
  stamps, `get_benchmark_data()` joins none of its tables with those of a dataset calculated now.
* Rules 29, 33, and 37 and rules 30, 34, and 38 now derive the day they judge instead of reading
  the day of life or day of occurrence stored on the infection form, which can be stale or
  missing. The day of life is the admission's day of life, day 1 for admission types 1 and 2 and
  for a form without a type and the recorded day for type 3, advanced by the days from the
  enrolment date to the event date; the day of the stay counts the day of admission as day 1 and
  is derived from the dates for every admission, so a wrong recorded admission type can no longer
  hide an early onset.
  The context fields `dol` and `dos` hold the derived days. An infection dated before the stay's
  first day is left to rules 12 to 14. Rules 29, 33, and 37 leave unjudged the infections of an
  enrolment without its admission event, which rule 26 reports for a completed enrolment, and of a
  type-3 admission without its day of life, which rule 46 reports. An exception that keeps an
  early-onset infection of an inborn infant on day of life 1 or 2 now needs a record for a rule 30,
  34, or 38 as well as for its rule 29, 33, or 37, since both families now fire.
* The package now holds the internal interval engine the reference report's figures rest on: the
  interval of the departments' quartiles between two order statistics with binomial ranks, a side
  open where its rank would rest on the lowest or highest department alone; the exact gamma and
  Clopper-Pearson intervals on the effective counts and denominators a design effect leaves; the
  bias-reduced cluster-robust (CR2) design effect with its Bell-McCaffrey degrees of freedom, for
  the clustering of episodes within patients and within departments, on counts, on a share, and on
  a mean; Kish's effective number of a department's patients; and the sparse-data,
  low-degrees-of-freedom, and few-patients flags beside the measure minima that cut a
  lower limit. None of it is exported.
* The report's rate tables now compute their figures' intervals with this engine:
  `get_usage_density_rate_table()`, `get_antibiotic_utilization_table()`,
  `get_incidence_density_rate_table()`, `get_surgery_rate_table()` and
  `get_ref_surgery_rate_table()`, `get_dev_ass_incidence_density_rate_table()`,
  `get_secondary_bsi_rate_table()`, `get_ssi_rate_table()` and
  `get_ref_ssi_rate_table()`, and the five infectious-agent tables —
  `get_infectious_agent_detection_rate_per_inf_type_table()`,
  `get_infectious_agent_detection_rate_per_agent_table()`,
  `get_infectious_agent_resistance_rate_table()`, `get_abr_infection_rate_table()`, and
  `get_resistance_test_rate_table()` — store, beside each figure, the interval's limits and the
  flags: `no_interval`, `few_departments`, `sparse_data`, `df_low`, and `few_patients`. A department's
  own figure stores besides the effective count or denominator that the sparse-data flag tests
  (`effective_value`), the degrees of freedom of its own design effect (`ci_df`), and the number of
  its patients that contribute a positive denominator of the row (`n_contributing_patients`). A
  reference stores its limits at one decimal and neither `effective_value` nor `ci_df`, since finer
  numbers can single out how the row's counts split over its departments; for the same reason, a
  pooled figure to which fewer than five departments contribute has no interval, and
  `few_departments` names this reason. It stores the departments' quartiles and the limits of their
  intervals at one decimal as well, as the reports print them, since each is one department's own
  figure or lies between two. The
  infectious-agent tables carry these columns for their per-type figures too, under
  the type's suffix, and for the tested shares, under their `tested_` prefix. A rate of counts
  per patients, patient-days, or device-days takes the exact Poisson (gamma) interval on the
  effective count over the effective exposure; a share takes the exact binomial
  (Clopper-Pearson) interval on effective counts, so no limit passes its whole.
  `include_quartiles` now selects the clustering the figures take where a builder computes its table
  from an import: `TRUE` builds the reference table, pooling its figures over the departments and
  resting the department quartiles on them, and `FALSE` builds a department's own table, whose
  intervals correct for the clustering of the department's episodes within its patients. Given a
  calculated reference dataset, `FALSE` returns the stored reference table without its quartile
  columns, whose figures stay pooled over the departments. A share of patient-days — a device, a ventilatory
  support, any antibiotic, a protective factor, a single substance — takes the exact binomial
  (Clopper-Pearson) interval on an effective number of days, with the binomial design effect, so no
  limit passes the measure's whole; a row that counts days per measure, an AWaRe category or an
  ATC5 group header, takes the exact Poisson (gamma) interval on effective days, which can pass it.
  A rate whose numerator counts events takes a design effect of 1 where it has none of its own to
  rest on and no reference gives it the network's, so its 0 then keeps the exact Poisson interval over
  its raw exposure.
  A pooled 0, a full pooled share, a share whose days exceed their denominator, and a pool of fewer
  than five departments store no limits, say so with `no_interval`, and are always flagged. A stay
  whose patient-days are unknown now leaves every figure that divides by days, and with it its known
  other days and its events: neither the figure nor the counts printed beside it carry such a stay,
  where such a stay formerly left those tables' sums unknown. A figure that divides no days keeps
  it: the Access share counts the substance-days of such a stay, and the antibiotic table holds a
  row for every substance and group entered on any stay and counts the patients of every entry
  (§13.6.1, §13.7); a validated import holds none, the validation pass reporting it as an error
  and the import removing the flagged patient. A stay whose form leaves the days of a device or of
  another factor blank leaves that row in the same way, in the usage table with its patient-days and
  in the device-associated table with its infections with that device, leaves with INV-days or
  NIV-days the row of any ventilatory support too, and counts in every other row,
  where one such stay formerly left the usage row without a figure. Where the stays so left out come
  from fewer than five departments, `calculate_reference_data()` keeps the row from telling their
  patient-days and patients: it withholds the row's contributors and stores the usage figure at one
  decimal, taken over all of the table's patient-days, by which it can be a few tenths too low, or,
  where that would still tell, a department's stays left out have 100 patient-days or more, or the
  table has fewer than 8,000, withholds it with its interval, while the row's days and
  quartiles stand (API design §13.1.6). The row of any ventilatory support can lose its days as well,
  in both tables, since the two kinds' days together less these are those of the stays that state only
  one kind. A row that every stay leaves
  stores no figure and a flag instead of stopping the calculation. The count and the rate stand on
  every event and day the row counts, those of a patient or department without the row's
  denominator included, which only the design effect leaves out: 3 device-associated sepses over
  110 device-days are 27.3 per 1000, though one of the patients has no day of the device. A benchmark
  table's backfilled rows stand by
  their side's role: a reference's backfilled 0 stores no limits, flags itself, and states its
  quartiles open, while a department's keeps its interval and carries the number of its patients
  that contribute to the row's denominator, `few_patients` being set below 9 of them alone. The row a
  dataset lacks prints a `pooled`
  0 wherever its side holds the figure's denominator and `NA` where it holds none: the day-dividing
  usage, antibiotic, and incidence-density tables over the side's patient-days, the infectious-agent
  detection tables and the ABR densities over the denominator their rows share, and surgery's share
  of patients operated over the side's patients each print a `pooled` 0; the surgery operations
  figure, a resistance table's row, and a row on a side that reports none of its infection type rest
  on no denominator and stay `NA`.
* `calculate_department_data()`, `calculate_reference_data()`, and
  `calculate_unwithheld_reference_data()` take the new argument
  `sparse_threshold`, the effective count or denominator below which the sparse-data flag marks a
  figure (API design §13.1.2): a whole number of at least 1, 16 by default, and refused otherwise. The
  calculated dataset records it as `metadata$sparse_threshold`. `get_benchmark_data()` refuses
  datasets whose tables were calculated at different thresholds with an error of class
  `neoipcr_benchmark_thresholds_differ`, reads a dataset calculated before the argument existed at
  16, joins datasets that share only counts, which carry no flag, whatever their thresholds, and
  gives the threshold of its tables as its element `sparse_threshold`.
* A small department's figures take the network's design effect (API design §13.1.4, item 4). A
  reference stores beside each figure how strongly the row's events or days cluster within patients,
  `design_effect` under the figure's prefix or suffix. It stands at one decimal, rounded up, and only
  where the row has at least 12 events in at least five departments, and for a share as many units
  without an event in as many. Where one department has more than half of these, it stands only if the
  reference tells in another way that they lie in at least five departments, since it would otherwise
  tell this department how the others' events split. The denominator has to reach 16 infections,
  detections, or patients operated on, or in a row over days 16 patients, but for the surgical site
  infection rate. A reference
  over a birth-weight class or a gestational-age range stores none. Given that reference as `ref`,
  `calculate_department_data()` gives the effect to every figure whose own rests on fewer than 8
  degrees of freedom, a 0, a share of 100 per cent, and a single patient's figure included, in place
  of the figure's own, and where the reference holds it back or lacks the row, as that of an infectious
  agent which no other department found, that of the row above; a department's
  dataset over a class or range takes the effects over all patients too. A department's 0 thus no longer reads as if its events
  were independent. The result names in `metadata$network_effects` the reference that offered its
  figures the effects, and `get_benchmark_data()` gives a 0 it fills in the same effect from that reference, or
  from the only one over the whole range it is given; with neither, the 0 takes what it takes without a
  reference. A table
  accessor asked for a reference's table without its quartiles leaves the effects out as well, and one
  that builds a table from an import gives none but for `get_ref_ssi_rate_table()`.
  Without `ref` nothing changes, and a reference stored without these columns supplies none.
* A dataset saved with its cache no longer answers a table builder from that cache where another
  version of the package, whose cached values differ, filled it: the figures are computed again.
* The department quartiles of these tables take the order-statistic interval: between the rates of
  two of the departments that enter the row, at the innermost ranks whose binomial tails hold at
  most two and a half per cent each. A side whose rank does not exist, or would rest on the lowest
  or highest rank alone, is stored open: its limit is `NA` and its flag — `q1_ci_lower_open` and
  its siblings — says so; a reader that gated on `!is.na(q1_ci_lower)` for all three quartiles at
  once must read the per-side flags now. `q1_zero_note`, `zero_departments`, and
  `entering_departments` say what an interval of [0, 0] covers.
* The new rule 73, a warning the validation pass keeps the patient for, flags a patient with a
  recorded gestational age and no recorded birth weight. The registration form of a site outside the
  NeoDeco trial asks for a birth weight only where the gestational age is missing, so such a record
  reaches the dataset as that form allows it. The birth weight divides the reports: these infants fall
  outside every birth-weight class while the overall report and the gestational-age reports keep them,
  and the Validation Report queries the missing value for the team to record it. The rule reads the
  gestational age only to stay disjoint from rule 57, the error that flags a record holding neither
  value.
* `calculate_department_data()` and `calculate_reference_data()` take about a third less time: the
  resistance tables find the node of the bundled tree each infectious agent is recorded at, and every
  reader and assertion builds a tibble's shape from its schema, at a fraction of the earlier cost.
* `calculate_reference_data()` now marks the cells a birth-weight class or
  gestational-age range's report withholds under API design §13.11.2 and blanks
  their measures, where it published the suppressed figures before: the part's
  overview counts and its birth-weight and gestational-age figures, every §13.3
  incidence-density row and the count of patients with a severe infection that
  leaves with the severe-infection row it counts, each §13.4 device-associated
  figure, and every §13.6 exposure-rate and exposed-patients row with the Access
  share.
  `calculate_unwithheld_reference_data()` is new: the same calculation with none of
  these cells withheld, for the audit that weighs a published dataset against what
  the same data would have printed; nothing published reads it, since a report
  benchmarked against it would print the very figures the edition withholds.
* A birth-weight class or gestational-age range reference dataset now stores only
  the rate tables its report prints: §13.3 incidence density with its
  severe-infection count, §13.4 device-associated incidence density, §13.6.1
  antibiotic usage density with its AWaRe groups and Access share, and §13.6.2
  exposed patients. A whole-range reference still builds every table; a class or
  range one stores none of the rest, because its report prints no row of them.
* A published run that bounds nothing takes a whole-range import:
  `calculate_reference_data()` without an `edition`, or with a list whose named
  bounds all stand `NULL`, now refuses an import that carries a range bound of its
  own (`neoipcr_invalid_edition`), since the bound such an import carries and the
  marks an unwithheld edition leaves off cannot be told apart by a reader. The
  import's own bound builds the same stored range through
  `calculate_unwithheld_reference_data()`, whose route the audit of a published
  edition takes. A refusal reached from a published run names the entry it was
  called from, not the build function beneath it.
* The unwithheld twin's dataset bears a mark its file carries:
  `metadata$edition_withholding` stands `"unwithheld"`, and `write_json()` keeps
  writing it, since the audit works from the file. The routes that read a reference
  for published output refuse a dataset so marked with class
  `neoipcr_unwithheld_reference`: the `get_*_table` accessors that take a
  reference, `calculate_department_data()` when it reads the twin as its `ref`,
  and `get_benchmark_data()` joining it, since a report or benchmark fed the twin
  would print the very cells the edition withholds. The three `get_*_table`
  accessors that take a dataset alone — `get_surgery_rate_table()`,
  `get_ssi_rate_table()`, and `get_cumulative_incidence_table()` — refuse every
  reference dataset with a plain type error, so the twin reaches none of their
  published output.
* Where the joint rules of API design §13.11.2 withhold a class or range report's
  overview counts, its surgical totals stand withheld beside them:
  `n_surgical_patients`, `n_surgical_procedures`, and `n_surgical_departments`
  are stored as withheld with the counts whose overview they head, so a marked
  dataset publishes nothing the report omits.
* A reference table accessor asked for a table a reference dataset stores none of
  — one bound to a birth-weight class or gestational-age range — now says so,
  naming the class or range edition, in place of the older refusal naming a
  recalculation that would answer `NULL` again. A whole-range dataset that
  predates the table keeps that refusal.
* `calculate_reference_data()` reports one birth-weight class or gestational-age range on its
  `edition` argument, and such an edition's report now counts its own part in the validation and
  reconciliation summaries. The whole-range import keeps, beside the public tables, what that
  recount reads from: `validationExempted` (the exempted findings, trimmed to the rule and the
  three key columns), `editionClassValues` (the birth weight, the total gestation days, and the
  gestational-age text of every patient a finding names, the pass-removed patients included,
  holding only the columns the returned patients table carries), and `reconciliationLog` (the
  per-record reconciliation log, trimmed to reconciliation, action, and keys) — each present
  exactly where the summary it feeds is populated, none of them landing in a calculated or
  published dataset, and `assert_data_protection()` refusing a kept slot that carries a column
  beyond these shapes. When an `edition` narrows the import to a birth-weight class or a
  gestational-age range, the narrowing judges each finding's patient by the bounds and eligibility
  the bounded import's own read applies — a missing stored total by the gestational-age text — and
  rebuilds the `validationSummary` and the `reconciliationSummary` on the import's own gates, so
  an edition reads as an import at its bounds. A dataset missing a slot its populated summary
  recounts from, or carrying one in a shape the import does not write, is refused for an edition
  (`neoipcr_edition_needs_kept_slots`); it reads unchanged for a run without one, and re-importing
  at the whole range is the way to an edition over it.
* The patient-day totals sum the days of the stays that record them (§13.2): the totals a dataset
  builds stand on its stays' recorded days, Kish's effective number of the patients weighs the
  patients whose days are known, and a department whose stays carry forms that record no days
  carries a missing total — no rate, no interval, and out of the patient-day quartiles, rather than
  coalescing to 0. A dataset holding no surveillance-end form records nothing and keeps its known 0.
  The stay whose days are blank no longer stands in the numerators the day rates divide: it leaves
  those figures whole, with its days, so a department that mixes known and blank stays reads its
  day rates over the stays that record days alone; a figure that divides no patient-days keeps the
  stay's entry and its patient (§13.1.4 item 5, §13.6.1, §13.7).
* `import_dhis2()` now reads the departments and their `IsTestunit` flag as one request per capture
  unit of the account, each narrowed to that capture unit's subtree by `filter=path:like:<capture
  unit>`, its answer checked against the capture unit asked, and the answers joined by organisation
  unit UID; the `/me` read asks the capture units' names and paths beside their ids to tell nested
  capture units from separate subtrees. Before, both reads used DHIS2's `withinUserHierarchy`
  parameter, which on DHIS2 2.42.0 to 2.42.7.1 and 2.43.0 to 2.43.2.1 joins all of the account's
  capture units into one path condition (DHIS2-22383, fixed in 2.43.3 and in no 2.42 tag yet): an
  account whose capture units stand in separate subtrees read no departments at all, and one
  whose capture units nest only the deepest subtree's. A DHIS2 answer that carries an organisation
  unit outside the capture unit asked is refused with the class
  `neoipcr_org_unit_outside_capture_unit`, naming the unit and the capture unit, since reading on
  would carry departments beyond the account's scope; an answer that carries one without the path
  asked for is refused with the class `neoipcr_org_unit_without_path`, and a failed read is refused
  naming the endpoint, the capture unit and the status. An account whose `/me` read carries no
  capture unit is refused with the class `neoipcr_account_without_capture_unit`: on 2.40 and 2.41,
  where an empty set of capture units restricted `withinUserHierarchy` nothing, such an account
   read every department; it is refused now, as an import without departments serves no report.
* `import_dhis2()` now asks the tracker endpoints to page nothing back in the form each DHIS2 line
  parses. One `skipPaging=true` on every request read whole on 2.40, where it is the only paging
  parameter, and silently returned the first page alone on 2.42 and later, where the tracker requests
  parse only `paging` and that defaults to true: such an import took the first 50 records for the
  whole result. The import now sends `paging=false` from 2.41 on and keeps `skipPaging=true` on
  2.40, which parses nothing else; 2.41 parses both parameters and refuses the pair when the two
  values are equal, so `paging=false` goes alone. Unpaged is not uncapped: the server still limits
  an unpaged tracked-entity query to its tracked-entity max-limit system setting (50,000 by default)
  with a silent SQL `LIMIT` that raises nothing, so an import past that ceiling reads short.
* `neoipcr_supported_versions()` names 2.41.11.0 in place of 2.41.9.0 and, for the first time,
  releases of the DHIS2 lines 2.42 (2.42.7.1) and 2.43 (2.43.3.0), so that `import_dhis2()` no longer
  warns on a server of these 2 lines. On a live server of each of the 3 releases, an import held as
  many patients, enrolments, and events as the server reported, and on 2.42.7.1 an account whose
  capture units stand in separate subtrees read both of its departments whole.
* `calculate_department_data()` and `calculate_reference_data()` under `use_cache = FALSE` compute
  on a cache private to the call. They still read no figure cached on the dataset before the call,
  but no longer write the figures they compute into the dataset's cache, which keeps its entries,
  and they compute each figure their tables share once rather than once for every table that reads
  it, which cuts a calculation's time on a small dataset by a third to a half. The exported table
  builders keep their meaning of `use_cache = FALSE`: they read no figure cached before the call,
  but cache the figures they compute on the dataset, as their help pages now say.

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
