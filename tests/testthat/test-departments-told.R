# How many departments a finished reference tells of, and which design effects it
# stores by that (`.departments_told()` and `.settle_network_effects()`,
# API-DESIGN.md §13.1.4 item 4).

# A network of departments of 6 kinds, repeated 1, 2, 4, 8, 16, and 32 times, so
# that a number of departments says which kinds it counts: each kind has its own
# devices, substances, operations, infections, infectious agents, and test
# results, drawn by `seed`, for 5 patients.
make_kinds_network_ds <- function(seed) {
  withr::local_seed(seed)
  n <- 5L
  has <- \(p) stats::runif(1L) < p
  days <- function(p) {
    if (!has(p)) return(rep(0L, n))
    of <- sample(c(0L, 0L, 6L, 12L, 20L), n, TRUE)
    if (any(of > 0L)) of else replace(of, 1L, 7L)
  }
  result <- function(agent, applies, p)
    dplyr::if_else(agent %in% applies & stats::runif(length(agent)) < p,
                   sample(c("yes", "no"), length(agent), TRUE), NA_character_)
  # Staphylococcus aureus, Escherichia coli, Klebsiella pneumoniae, an
  # Enterococcus, Staphylococcus epidermidis, Acinetobacter baumannii, a second
  # Enterococcus, a Micrococcus, and one that the laboratory could not identify.
  agents <- c(934L, 1807L, 390L, 503L, 810L, 1660L, 2345L, 100L, 3561L)
  kind <- function() {
    stays <- tibble::tibble(
      patient_days = 60L + sample(40L, n), cvc_days = days(.6),
      pvc_days = days(.5), inv_days = days(.6), niv_days = days(.5),
      ab_days = days(.7), human_milk_days = days(.5),
      kangaroo_care_days = days(.4), probiotic_days = days(.5)) |>
      dplyr::mutate(vs_days = .data$inv_days + .data$niv_days)
    type <- rep(c("bsi", "hap", "nec"), c(
      has(.8) * sample(6L, 1L), has(.6) * sample(3L, 1L),
      has(.6) * sample(3L, 1L)))
    drawn <- \(values) sample(values, length(type), TRUE)
    forms <- tibble::tibble(
      event_type_key = type, stay = drawn(seq_len(n)), dev_ass = drawn(0:2),
      no_pos_culture = dplyr::if_else(type == "bsi", drawn(1:3) == 1L, NA),
      sec_bsi = dplyr::if_else(type == "bsi", NA, drawn(c("1", "0", NA))))
    # An infection associated with a device stands on a stay with its days.
    device <- list(bsi = c("cvc_days", "pvc_days"),
                   hap = c("niv_days", "inv_days"))
    for (i in which(forms$dev_ass > 0L)) {
      with_days <- which(
        stays[[c(device[[type[[i]]]], "", "")[[forms$dev_ass[[i]]]]]] > 0L)
      if (length(with_days)) forms$stay[[i]] <- with_days[[1L]]
      else forms$dev_ass[[i]] <- 0L
    }
    forms$dev_ass <- dplyr::if_else(
      type == "nec", NA, as.character(forms$dev_ass))
    # Up to 4 patients operated on, some of them with an SSI: on the abdomen, for
    # a hernia, and on the brain, the second code of the abdomen in a stratum.
    operated <- if (has(.7)) sample(n, sample(4L, 1L)) else integer()
    infected <- if (has(.7)) operated[stats::runif(length(operated)) < .6]
      else integer()
    codes <- sample(c("PAK.FC.AA", "KBF.LI.AA", "PAM.MK.AA", "MAA.FA.AA"), 2L)
    type <- c(type, rep(c("pro", "ssi"),
                        c(length(operated), length(infected))))
    forms <- dplyr::bind_rows(
      forms,
      tibble::tibble(event_type_key = "pro", stay = operated,
                     code = sample(codes, length(operated), TRUE)),
      tibble::tibble(
        event_type_key = "ssi", stay = infected,
        infection_type = sample(c("1", "2", "3"), length(infected), TRUE),
        sec_bsi = sample(c("1", "0", NA), length(infected), TRUE)))
    of_kind <- agents[stats::runif(length(agents)) < .45]
    share <- sample(c(0, .5, 1), 5L, TRUE)
    # Some positive cultures name no infectious agent.
    named <- which((forms$no_pos_culture %in% FALSE & drawn(1:6) > 1L) |
                     (type == "ssi" & drawn(1:2) == 1L) |
                     (type != "pro" & forms$sec_bsi %in% "1"))
    agent <- sample(c(of_kind, agents[c(1L, 1L)[!length(of_kind)]]),
                    length(named), TRUE)
    findings <- tibble::tibble(
      form = named, pathogen_key = agent,
      secondary_bsi = forms$sec_bsi[named] %in% "1",
      `3gcr` = result(agent, c(1807L, 390L), share[[1L]]),
      car = result(agent, c(1807L, 390L, 1660L), share[[2L]]),
      cor = result(agent, c(1807L, 390L, 1660L), share[[3L]]),
      mrsa = result(agent, 934L, share[[4L]]),
      vre = result(agent, c(503L, 2345L), share[[5L]]))
    substances <- purrr::map(
      c("J01CA04", "J01MA09", "J01GB03"), \(code) tibble::tibble(
        stay = seq_len(n), substance_code = code, days = days(.55))) |>
      purrr::list_rbind()
    list(stays = stays, forms = forms, findings = findings,
         substances = substances[substances$days > 0L, ])
  }
  departments <- replicate(6L, kind(), simplify = FALSE)[
    rep(1:6, 2L^(0:5))]
  gather <- function(part) purrr::list_rbind(purrr::map(departments, part),
                                             names_to = "department_key")
  forms <- gather("forms")
  first_form <- c(0L, cumsum(purrr::map_int(departments, \(d) nrow(d$forms))))
  of_department <- \(frame) dplyr::mutate(
    frame, stay = .data$stay + (.data$department_key - 1L) * n)
  ds <- make_clustered_calc_test_ds(
    dplyr::mutate(gather("stays"), patient_key = dplyr::row_number()),
    forms = of_department(forms),
    findings = gather("findings") |>
      dplyr::mutate(form = .data$form + first_form[.data$department_key]) |>
      dplyr::select(!"department_key"),
    substances = dplyr::select(of_department(gather("substances")),
                               !"department_key"))
  # An SSI follows its procedure by 9 days.
  procedures <- which(ds$events$event_type_key == "pro")
  ds$events$occurredAt[procedures] <- as.Date("2024-02-01")
  ds$events$occurredAt[ds$events$event_type_key == "ssi"] <-
    as.Date("2024-02-10")
  ds$surgeryData <- make_test_surgery_data(
    ds$events$event_key[procedures],
    main_procedure_code = forms$code[forms$event_type_key == "pro"])
  ds
}

# The finished reference of the dataset `ds` with, in the place of each design
# effect, the number of departments with an event (`design_effect`), with a unit
# (`design_effect_uneven`), and with a unit without an event
# (`design_effect_rest_uneven`), and nothing settled.
reference_of_numbers <- function(ds) {
  number <- function(y, w, patient, estimation, family, over_days) {
    department <- estimation$department[match(patient, estimation$patient)]
    of <- \(v) as.numeric(length(unique(department[w > 0 & v > 0])))
    tibble::tibble(
      design_effect = of(y), design_effect_uneven = of(w),
      design_effect_rest_uneven = if (family == "binomial") of(w - y)
        else NA_real_)
  }
  # The surgical site infection table estimates its own, from the SSIs by the
  # department of their procedure.
  with_ssi <- 0
  local_mocked_bindings(
    .network_design_effect = number,
    .effect_has_events = function(events) {
      with_ssi <<- as.numeric(sum(events > 0))
      TRUE
    },
    .stored_design_effect = \(x) with_ssi,
    .effect_is_uneven = \(events) NA_real_,
    .settle_network_effects = identity)
  calculate_reference_data(ds, use_cache = FALSE)
}

# Each figure whose effect a reference stores, by row: the true numbers of
# departments with an event, with a unit, and with a unit without an event that
# `reference_of_numbers()` holds, beside those of which the finished reference
# tells.
numbers_told <- function(numbers) {
  figures <- neoipcr:::.network_effect_figures()
  finished <- numbers
  for (slot in unique(figures$slot))
    finished[[slot]] <- finished[[slot]][
      !grepl("design_effect", names(finished[[slot]]))]
  told <- neoipcr:::.departments_told(finished)
  rows <- purrr::pmap(
    figures,
    function(slot, prefix, suffix, ...) {
      row <- neoipcr:::.effect_rows(numbers[[slot]], slot)
      of <- function(of, column) {
        set <- neoipcr:::.effect_set(slot, row, of, prefix, suffix)
        tibble::tibble(
          set = set,
          number = numbers[[slot]][[paste0(prefix, column, suffix)]],
          told = unname(told[set]))
      }
      dplyr::bind_rows(of("events", "design_effect"),
                       of("units", "design_effect_uneven"),
                       of("rest", "design_effect_rest_uneven"))
    }) |>
    purrr::list_rbind()
  list(finished = finished, rows = rows[!is.na(rows$number), ])
}

# The columns of a finished reference that count no departments, by their full
# names, so that a column that a table gains is none of them: the events, the
# units, and the patients, and by their form the rates, their limits, and the
# quartiles.
columns_of_no_departments <- c(
  "level", "total", "tested", "tested_n", "tested_total", "followup_n",
  "total_n",
  paste0("n", c("", "_bsi", "_hap", "_nec", "_ssi", "_total_only",
                "_agent_unclassified", "_patients", "_patients_operated",
                "_operations", "_procedures", "_present_at_surgery",
                "_receiving", "_any_antibiotic")),
  paste0("total_", c("bsi", "hap", "nec", "ssi")),
  "tested_n_contributing_patients",
  paste0("n_contributing_patients", c("", "_bsi", "_hap", "_nec", "_ssi",
                                      "_share", "_operations")))
figure_columns <- paste0(
  "^(tested_|followup_)?(pooled|ci_lower|ci_upper|q[123](_ci_(lower|upper))?)",
  "(_(bsi|hap|nec|ssi|share|operations))?$")

# Every other number of the finished reference, by its place, and what enters a
# row's quartiles less what is 0 there.
published_numbers <- function(finished) {
  slots <- purrr::keep(unclass(finished), is.data.frame)
  slots <- slots[!names(slots) %in% c(
    "validationSummary", "reconciliationSummary", "withheld",
    "birth_weight_figure", "gestational_age_figure")]
  of_tables <- purrr::imap(slots, function(tbl, slot) {
    row <- do.call(paste, c(lapply(
      tbl[vapply(tbl, \(v) is.character(v) || is.factor(v), NA)],
      as.character), sep = "|"))
    if (length(row) == 0L) row <- as.character(seq_len(nrow(tbl)))
    for (zero in grep("zero_departments", names(tbl), value = TRUE))
      tbl[[paste("not", zero)]] <-
        tbl[[sub("zero_", "entering_", zero)]] - tbl[[zero]]
    columns <- names(tbl)[vapply(tbl, is.numeric, NA)]
    columns <- columns[!columns %in% columns_of_no_departments &
                         !grepl(figure_columns, columns)]
    purrr::map(columns, \(column) tibble::tibble(
      place = paste(slot, column, row), value = as.numeric(tbl[[column]]))) |>
      purrr::list_rbind()
  })
  counts <- purrr::keep(unclass(finished), \(slot) is.numeric(slot) &&
                          length(slot) == 1L)
  dplyr::bind_rows(purrr::list_rbind(of_tables), tibble::tibble(
    place = names(counts), value = as.numeric(unlist(counts))))
}

# The sets of at least 5 departments of which the finished references `networks`
# do not tell, although a number of theirs is this set's in each of them.
unnoticed <- function(networks) {
  untold <- purrr::map(networks, \(network) network$rows |>
                         dplyr::filter(.data$number >= 5, .data$told < 5))
  numbers <- purrr::map(networks, \(network)
                        published_numbers(network$finished))
  sets <- purrr::reduce(purrr::map(untold, "set"), intersect)
  purrr::keep(sets, \(set) length(purrr::reduce(
    purrr::map2(untold, numbers, \(rows, places)
                places$place[places$value %in% rows$number[rows$set == set]]),
    intersect)) > 0L)
}

test_that("a finished reference gives the departments of no row away that it is not known to tell of", {
  # These two networks have no number in common by chance.
  numbers <- purrr::map(c(16L, 21L), \(seed)
                        reference_of_numbers(make_kinds_network_ds(seed)))
  networks <- purrr::map(numbers, numbers_told)
  for (network in networks) {
    more <- dplyr::filter(network$rows, .data$told > .data$number)
    expect_identical(more$set, character())
    expect_gt(sum(network$rows$told >= 5 & network$rows$told < 63), 200L)
  }
  expect_identical(unnoticed(networks), character())

  # A column that comes to count the departments of a table's rows is noticed,
  # under whatever name.
  for (column in c("affected", "n_affected")) {
    with_column <- purrr::map2(networks, numbers, function(network, numbers) {
      network$finished$dev_ass_incidence_density_rate_table[[column]] <-
        numbers$dev_ass_incidence_density_rate_table$design_effect
      network
    })
    expect_match(unnoticed(with_column), "dev_ass_incidence_density_rate_table",
                 fixed = TRUE, label = column)
  }
})

# What the columns and slots `...` of a reference tell of the set `set`.
told_of <- function(set, ...)
  unname(neoipcr:::.departments_told(list(...))[set])

test_that("the numbers beside a row's quartiles tell how many departments have an event or none", {
  usage <- function(...) tibble::tibble(
    factor = "human_milk", n = 900L, pooled = 40, few_departments = FALSE,
    entering_departments = 20L, zero_departments = 8L, q1 = 0, q2 = 35,
    q3 = 80, quartile_departments = 20L, ...)
  of <- \(of) paste("usage_density_rate_table", of, "human_milk")
  told <- \(set, ...) told_of(of(set), usage_density_rate_table =
                                dplyr::mutate(usage(), ...))
  expect_equal(told("events"), 12)
  # Of 20 rates, the third quartile lies between the 15th and the 16th, the
  # median between the 10th and the 11th.
  expect_equal(told("rest"), 15)
  expect_equal(told("rest", q3 = 100), 10)
  expect_equal(told("rest", q3 = 100, q2 = 100, q1 = 100), 0)
  # An antibiotic's days stand per 1000 patient-days. The days of its group can
  # pass them, and no patient-day is known to be without one.
  rows <- c("J01CA04", "J01CA")
  expect_equal(
    told_of(paste("antibiotic_utilization_table rest", rows),
            antibiotic_utilization_table = tibble::tibble(
              row_id = rows, atc5_group = "J01CA",
              row_type = c("substance", "atc5"), n = 900L, q1 = 0,
              q2 = 120, q3 = 300, entering_departments = 20L,
              zero_departments = 8L, entering_departments_share = NA_integer_,
              zero_departments_share = NA_integer_)), c(15, 0))
  # A row without them tells nothing, and one of few departments so little.
  hidden <- \(set, ...) told(
    set, entering_departments = NA, zero_departments = NA, q1 = NA_real_,
    q2 = NA_real_, q3 = NA_real_, ...)
  expect_equal(hidden("events"), 0)
  expect_equal(hidden("units"), 20)
  expect_equal(hidden("units", quartile_departments = 3L), 5)
  expect_equal(hidden("units", quartile_departments = 3L,
                      few_departments = TRUE), 3)
  # A stored effect tells of 5, and in a share of as many with a unit without an
  # event.
  expect_equal(hidden("events", design_effect = 1.4), 5)
  expect_equal(hidden("rest", design_effect = 1.4), 5)
  expect_equal(hidden("events", design_effect = NA_real_), 0)
})

test_that("a rate tells of no unit without an event", {
  # Quartiles below 100 and a stored effect, as they would tell of it in a share.
  rate <- function(...) tibble::tibble(
    ..., n = 40L, n_operations = 40L, n_patients_operated = 35L, total = 35L,
    n_agent_unclassified = 0L, entering_departments = 20L,
    zero_departments = 8L, q1 = 1, q2 = 1.1, q3 = 1.3, design_effect = 1.2,
    q1_operations = 1, q2_operations = 1.1, q3_operations = 1.3,
    entering_departments_operations = 20L, zero_departments_operations = 0L,
    entering_departments_share = NA_integer_,
    zero_departments_share = NA_integer_, design_effect_operations = 1.2,
    node_id = NA_character_, parent_id = NA_character_)
  told <- neoipcr:::.departments_told(list(
    usage_density_rate_table = rate(factor = "a"),
    surgery_rate_table = rate(pro_cat = "overall"),
    ssi_rate_table = rate(row_id = "overall", row_kind = "overall",
                          parent_group = NA_character_, n_ssi = 40L),
    incidence_density_rate_table = rate(inf = "nec"),
    dev_ass_incidence_density_rate_table = rate(dev = "niv"),
    infectious_agent_detection_rate_per_agent_table = rate(level = 0L),
    abr_infection_rate_table = rate(abr = "mrsa")))
  sets <- c("usage_density_rate_table rest a",
            "surgery_rate_table rest_operations overall",
            "ssi_rate_table rest overall",
            "incidence_density_rate_table rest nec",
            "dev_ass_incidence_density_rate_table rest niv",
            "infectious_agent_detection_rate_per_agent_table rest Total",
            "abr_infection_rate_table rest mrsa|Total")
  expect_identical(unname(told[sets]), rep(0, length(sets)))
  expect_true(all(told[sub(" rest", " events", sets, fixed = TRUE)] >= 5))
})

test_that("a row tells of the departments of another one as far as their counts reach", {
  density <- function(n_nec, n_surgical)
    tibble::tibble(inf = c("nec", "nec_surgical", "nec_medical"),
                   n = c(n_nec, n_surgical, n_nec - n_surgical),
                   n_agent_unclassified = NA_integer_)
  secondary <- tibble::tibble(
    event_type_key = "nec", n = 3L, followup_n = 10L, total_n = 20L)
  entries <- tibble::tibble(
    table = "secondary_bsi_rate_table", abr = NA_character_, row = "nec",
    n_departments = 9L)
  told <- function(row, n_nec, n_surgical, entries_ = entries)
    told_of(paste("incidence_density_rate_table events", row),
            incidence_density_rate_table = density(n_nec, n_surgical),
            secondary_bsi_rate_table = secondary, table_contributors = entries_)
  # Of the 20 NEC in 9 departments, 1 lies on a stay without patient-days, and 2
  # of the others are surgical.
  expect_equal(told("nec", 20L, 2L), 9)
  expect_equal(told("nec", 19L, 2L), 8)
  expect_equal(told("nec_medical", 19L, 2L), 6)
  expect_equal(told("nec_surgical", 19L, 2L), 0)
  expect_equal(told("nec_medical", 20L, 0L), 9)
  # A number that the reference withholds tells nothing.
  withheld <- dplyr::mutate(entries, n_departments = NA_integer_)
  expect_equal(told("nec", 20L, 2L, withheld), 0)
  # Ten of the 20 are followed up, 3 of these with a secondary BSI.
  of_secondary <- \(of, n_departments) told_of(
    paste("secondary_bsi_rate_table", of, "nec"),
    secondary_bsi_rate_table = secondary,
    table_contributors = dplyr::mutate(entries,
                                       n_departments = !!n_departments))
  expect_equal(of_secondary("units", 16L), 6)
  expect_equal(of_secondary("rest", 16L), 3)
  expect_equal(of_secondary("events", 16L), 0)
})

test_that("a row beside another one tells what this leaves over, but for infections with several infectious agents", {
  detected <- function(agents) tibble::tibble(
    node_id = c(NA, "gram_reaction|positive", "gram_reaction|negative",
                "bacteria"),
    parent_id = NA_character_, n = c(agents, 25L, 16L, 40L), total = 40L,
    entering_departments = c(NA, 18L, 18L, NA),
    zero_departments = c(NA, 1L, 9L, NA))
  told <- \(of, row, agents) told_of(
    paste("infectious_agent_detection_rate_per_agent_table", of, row),
    infectious_agent_detection_rate_per_agent_table = detected(agents))
  # The 16 infections with a Gram-negative infectious agent, in 9 departments,
  # have no Gram-positive one but for the 1 in which 2 were found.
  expect_equal(told("rest", "gram_reaction|positive", 41L), 8)
  expect_equal(told("rest", "gram_reaction|positive", 40L), 9)
  expect_equal(told("rest", "gram_reaction|negative", 40L), 17)
  # The bacteria are no value of the same attribute.
  expect_equal(told("rest", "bacteria", 40L), 0)
})

entry_of <- function(table, row, n_departments, abr = NA_character_)
  tibble::tibble(table = table, abr = abr, row = row,
                 n_departments = n_departments)

test_that("the days of a device or factor tell by the patients exposed and the infections' denominators", {
  factors <- c("cvc", "human_milk", "kangaroo_care")
  told <- told_of(
    paste("usage_density_rate_table events", c(factors, "pvc")),
    usage_density_rate_table = tibble::tibble(factor = c(factors, "pvc"),
                                              n = 100L),
    # Of 20 departments, 8 have no patient exposed; at least 5 have exposed
    # patients; 9 have at least 5 of them.
    patients_exposed_table = tibble::tibble(
      factor = rep(factors, 2L),
      measure = rep(c("patients_exposed", "mean_days"), each = 3L),
      pooled = 4, entering_departments = c(20L, NA, NA, NA, NA, NA),
      zero_departments = c(8L, NA, NA, NA, NA, NA),
      quartile_departments = c(20L, 0L, 0L, 0L, 0L, 9L),
      few_departments = c(FALSE, FALSE, FALSE, TRUE, FALSE, FALSE)),
    dev_ass_incidence_density_rate_table = tibble::tibble(dev = "pvc", n = 3L),
    table_contributors = entry_of("dev_ass_incidence_density_rate_table", "pvc",
                                  7L))
  expect_equal(told, c(12, 5, 9, 7))
})

test_that("the antibiotics and the operations tell by the patients who had them", {
  expect_equal(
    told_of("antibiotic_utilization_table events J01CA04",
            antibiotic_utilization_table = tibble::tibble(
              row_id = "J01CA04", atc5_group = "J01CA",
              row_type = "substance", n = 30L,
              entering_departments_share = 20L,
              zero_departments_share = 14L)), 6)
  # Ten departments operate, 7 of 18 on the abdomen, and 3 have procedures for
  # the SSI rate in neurosurgery.
  groups <- c("overall", "abdominal_surgery", "neurosurgery")
  expect_equal(
    told_of(paste("surgery_rate_table events_operations", groups),
            surgery_rate_table = tibble::tibble(
              pro_cat = groups, n_operations = c(40L, 20L, 5L),
              n_patients_operated = c(35L, 16L, 5L),
              entering_departments_share = c(NA, 18L, NA),
              zero_departments_share = c(NA, 11L, NA)),
            n_surgical_departments = 10L,
            table_contributors = entry_of("ssi_rate_table",
                                          "group|neurosurgery", 3L)),
    c(10, 7, 3))
})

# The relations between 2 sets of departments, an inner one with 18 events or
# units and an outer one with 20, each on the tables that hold these alone.
# `tables` gives them with one of the sets stated to be at least 5 departments:
# by a stored effect, by `few_departments`, or by an entry of
# `table_contributors`. Then the outer set has at least 5, and the inner one 3,
# or as `outer_told` and `inner_told` say.
relation <- function(inner, outer, tables, outer_told = 5, inner_told = 3)
  list(inner = inner, outer = outer, tables = tables, outer_told = outer_told,
       inner_told = inner_told)
effect <- \(states) dplyr::if_else(states, 1.2, NA)
entry <- \(table, row, states, abr = NA_character_)
  entry_of(table, row, dplyr::if_else(states, 5L, NA), abr)

# The relation of 2 rows of one table, the outer one first.
of_rows <- function(slot, rows, prefix = "", suffix = "") {
  figures <- neoipcr:::.network_effect_figures()
  figure <- figures[figures$slot == slot & figures$prefix == prefix &
                      figures$suffix == suffix, ]
  sets <- neoipcr:::.effect_set(slot, neoipcr:::.effect_rows(rows, slot),
                                prefix = prefix, suffix = suffix)
  relation(sets[[2L]], sets[[1L]], function(inner, outer) {
    rows[[figure$events]] <- c(20, 18)
    if (!is.na(figure$units)) rows[[figure$units]] <- 90
    rows[[paste0(prefix, "design_effect", suffix)]] <- effect(c(outer, inner))
    stats::setNames(list(rows), slot)
  })
}

test_that("each row tells of the departments of the row above it, and this one of its own", {
  none <- NA_character_
  nodes <- tibble::tibble(node_id = c("bacteria", "cocci"),
                          parent_id = c(NA, "bacteria"))
  rates <- dplyr::mutate(nodes, abr = "mrsa", n = 1, total = 90, tested_n = 1,
                         tested_total = 90)
  drugs <- tibble::tibble(
    row_id = c("J01CA", "J01CA04"), atc5_group = "J01CA",
    row_type = c("atc5", "substance"), entering_departments_share = NA,
    zero_departments_share = NA)
  operations <- tibble::tibble(
    pro_cat = c("overall", "neurosurgery"), entering_departments_share = NA,
    zero_departments_share = NA)
  infections <- \(outer, inner) of_rows(
    "incidence_density_rate_table",
    tibble::tibble(inf = c(outer, inner), n_agent_unclassified = NA))
  devices <- \(inner) of_rows("dev_ass_incidence_density_rate_table",
                              tibble::tibble(dev = c("vs", inner)))
  ssi <- \(kinds, rows, group = none) of_rows(
    "ssi_rate_table",
    tibble::tibble(row_kind = kinds, row_id = rows,
                   parent_group = c(none, group)))
  relations <- list(
    of_rows("usage_density_rate_table",
            tibble::tibble(factor = c("access_share", "a"))),
    of_rows("usage_density_rate_table",
            tibble::tibble(factor = c("watch_share", "w"))),
    of_rows("usage_density_rate_table",
            tibble::tibble(factor = c("reserve_share", "r"))),
    of_rows("antibiotic_utilization_table", drugs),
    of_rows("surgery_rate_table", operations, suffix = "_operations"),
    infections("nec", "nec_medical"), infections("bsi", "bsi_clinical"),
    infections("si", "bsi"), infections("si", "hap"),
    devices("inv"), devices("niv"),
    of_rows("resistance_test_rate_table",
            tibble::tibble(abr = "car", cond = c("routine", "if_3gcr"))),
    ssi(c("overall", "depth"), c("overall", "depth|organ_space")),
    ssi(c("overall", "group"), c("overall", "group|neurosurgery")),
    ssi(c("group", "stratum"),
        c("group|neurosurgery", "stratum|neurosurgery|contaminated"),
        "neurosurgery"),
    ssi(c("group", "remainder"),
        c("group|neurosurgery", "remainder|neurosurgery"), "neurosurgery"),
    of_rows("infectious_agent_detection_rate_per_agent_table", nodes),
    of_rows("infectious_agent_detection_rate_per_agent_ontology_table", nodes,
            suffix = "_bsi"),
    of_rows("abr_infection_rate_table", dplyr::mutate(nodes, abr = "mrsa")),
    of_rows("abr_infection_rate_ontology_table", tibble::tibble(
      abr = "mrsa", node_id = c(none, "bacteria"), parent_id = none)),
    of_rows("infectious_agent_resistance_rate_table", rates),
    of_rows("infectious_agent_resistance_rate_table", rates,
            prefix = "tested_"))
  for (r in relations) {
    expect_equal(rlang::exec(told_of, r$outer, !!!r$tables(TRUE, FALSE)), 5,
                 label = paste(r$outer, "by", r$inner))
    expect_equal(rlang::exec(told_of, r$inner, !!!r$tables(FALSE, TRUE)), 3,
                 label = paste(r$inner, "by", r$outer))
  }
})

test_that("each table tells of the departments of the rows of another one that count the same or some of it", {
  set <- neoipcr:::.effect_set
  none <- NA_character_
  usage <- "usage_density_rate_table"
  density <- "incidence_density_rate_table"
  devices <- "dev_ass_incidence_density_rate_table"
  secondary <- "secondary_bsi_rate_table"
  testing <- "infectious_agent_detection_rate_per_inf_type_table"
  detected <- "infectious_agent_detection_rate_per_agent_table"
  resistance <- "infectious_agent_resistance_rate_table"
  resistant <- "abr_infection_rate_table"
  completeness <- "resistance_test_rate_table"
  named <- \(...) rlang::list2(...)
  infections <- function(type, n, ..., unclassified = NA_integer_)
    tibble::tibble(inf = type, n = n, n_agent_unclassified = unclassified, ...)
  tested <- function(type, n, tested, total, ...)
    tibble::tibble(inf = type, n = n, tested = tested, total = total,
                   pooled = 1, tested_pooled = 1, ...)
  followed <- function(type, n, followup_n, total_n, ...)
    tibble::tibble(event_type_key = type, n = n, followup_n = followup_n,
                   total_n = total_n, pooled = 1, ...)
  agents <- function(node_id, n, total, ...)
    tibble::tibble(node_id = node_id, parent_id = none, n = n, total = total,
                   pooled = 1, ...)
  of_type <- function(type, ...) {
    columns <- list(...)
    names(columns) <- paste0(names(columns), "_", type)
    tibble::tibble(!!!columns)
  }
  rates <- function(n, total, tested_n, tested_total, ...)
    tibble::tibble(abr = "mrsa", node_id = "cocci", parent_id = none, n = n,
                   total = total, tested_n = tested_n,
                   tested_total = tested_total, pooled = 1, tested_pooled = 1,
                   ...)
  tests <- function(abr, cond, n, total, ...)
    tibble::tibble(abr = abr, cond = cond, n = n, total = total, pooled = 1,
                   ...)
  densities <- function(abr, node_id, n, ...)
    tibble::tibble(abr = abr, node_id = node_id, parent_id = none, n = n, ...)
  members <- paste(resistance, "detections mrsa|cocci")

  relations <- c(
    list(
      # The days of a device are the denominator of its infections.
      relation(
        set(usage, "cvc"), set(devices, "cvc", "units"),
        \(inner, outer) named(
          !!usage := tibble::tibble(factor = "cvc", n = 90,
                                    design_effect = effect(inner)),
          !!devices := tibble::tibble(dev = "cvc", n = 1, pooled = 1,
                                      few_departments = !outer)),
        inner_told = 5)),
    # The days of the other categories are none of a share's own.
    purrr::imap(
      list(access_share = c("w", "r", "nc", "watch_share", "reserve_share"),
           watch_share = c("a", "r", "nc", "access_share", "reserve_share"),
           reserve_share = c("a", "w", "nc", "access_share", "watch_share")),
      \(others, share) purrr::map(others, \(other) relation(
        set(usage, other), set(usage, share, "rest"),
        \(inner, outer) named(!!usage := tibble::tibble(
          factor = c(share, other), n = 90,
          design_effect = effect(c(outer, inner)))),
        inner_told = 0))) |>
      purrr::list_flatten(name_spec = "{outer}"),
    # All substance-days are the denominator of each share.
    purrr::map(c("watch_share", "reserve_share"), \(share) relation(
      set(usage, share, "units"), set(usage, "access_share", "units"),
      \(inner, outer) named(!!usage := tibble::tibble(
        factor = c("access_share", share), n = 90, pooled = 10,
        few_departments = !c(outer, inner))),
      inner_told = 5)),
    # The infections of a type: in the density, those of a device, followed up,
    # tested, and after surgery.
    purrr::map(c("bsi", "hap"), \(type) relation(
      set(density, type), paste("infections", type),
      \(inner, outer) named(
        !!density := infections(type, 18, design_effect = effect(inner)),
        !!testing := tested(type, 1, 2, 20),
        table_contributors = entry(testing, type, outer)))),
    list(relation(
      set(density, "nec"), "infections nec",
      \(inner, outer) named(
        !!density := infections("nec", 18, design_effect = effect(inner)),
        !!secondary := followed("nec", 1, 2, 20),
        table_contributors = entry(secondary, "nec", outer)))),
    purrr::map2(c("cvc", "pvc", "vs"), c("bsi", "bsi", "hap"), \(device, type)
      relation(
        set(devices, device), set(density, type),
        \(inner, outer) named(
          !!devices := tibble::tibble(dev = device, n = 18,
                                      design_effect = effect(inner)),
          !!density := infections(type, 20, design_effect = effect(outer))))),
    purrr::map(c("nec", "hap", "ssi"), \(type) relation(
      set(secondary, type, "units"), paste("infections", type),
      \(inner, outer) named(
        !!secondary := followed(type, 1, 18, 20, few_departments = !inner),
        table_contributors = entry(secondary, type, outer)))),
    list(
      relation(
        set(testing, "hap", "units"), "infections hap",
        \(inner, outer) named(
          !!testing := tested("hap", 1, 18, 20, few_departments = !inner),
          table_contributors = entry(testing, "hap", outer))),
      relation(
        set(testing, "hap", "units", prefix = "tested_"), "infections hap",
        \(inner, outer) named(
          !!testing := tested("hap", 1, 2, 20,
                              tested_few_departments = !inner),
          table_contributors = entry(testing, "hap", outer)),
        inner_told = 5),
      relation(
        set(testing, "hap", prefix = "tested_"), set(testing, "hap", "units"),
        \(inner, outer) named(!!testing := tested(
          "hap", 1, 20, 90, few_departments = !outer,
          tested_design_effect = effect(inner))),
        inner_told = 5),
      relation(
        set("ssi_rate_table", "overall"), "infections ssi",
        \(inner, outer) named(
          ssi_rate_table = tibble::tibble(
            row_kind = "overall", parent_group = none, row_id = "overall",
            n_ssi = 18, design_effect = effect(inner)),
          !!testing := tested("ssi", 1, 2, 20),
          table_contributors = entry(testing, "ssi", outer))),
      # The kinds of sepsis with an infectious agent and without.
      relation(
        set(density, "bsi_commensal"), set(testing, "bsi"),
        \(inner, outer) named(
          !!density := infections("bsi_commensal", 18,
                                  design_effect = effect(inner)),
          !!testing := tested("bsi", 20, 90, 90,
                              design_effect = effect(outer)))),
      relation(
        set(density, "bsi_clinical"), set(testing, "bsi", "rest"),
        \(inner, outer) named(
          !!density := infections("bsi_clinical", 18,
                                  design_effect = effect(inner)),
          !!testing := tested("bsi", 70, 90, 90,
                              design_effect = effect(outer))))),
    # Those of a recognized pathogen that the list cannot classify can name none,
    # and a number of these that is withheld leaves it open how many do.
    purrr::pmap(
      list(c(0L, 1L, NA), c(5, 4, 0), c(3, 2, 0)),
      \(unclassified, outer_told, inner_told) relation(
        set(density, "bsi_recognized"), set(testing, "bsi"),
        \(inner, outer) named(
          !!density := infections(
            c("bsi", "bsi_recognized"), c(90, 18),
            unclassified = c(unclassified, NA),
            design_effect = effect(c(FALSE, inner))),
          !!testing := tested("bsi", 20, 90, 90,
                              design_effect = effect(outer))),
        outer_told, inner_told)),
    list(
      # The infections with an infectious agent, of a type and altogether.
      relation(
        set(detected, "Total", "units", suffix = "_nec"),
        set(detected, "Total", "units"),
        \(inner, outer) named(!!detected := dplyr::bind_cols(
          agents(none, 90, 20, few_departments = !outer),
          of_type("nec", n = 60, total = 18, pooled = 1,
                  few_departments = !inner)))),
      relation(
        set(detected, "Total", "units", suffix = "_hap"), "infections hap",
        \(inner, outer) named(
          !!detected := dplyr::bind_cols(
            agents(none, 90, 90, few_departments = TRUE),
            of_type("hap", n = 90, total = 18, pooled = 1,
                    few_departments = !inner)),
          !!testing := tested("hap", 1, 2, 20),
          table_contributors = entry(testing, "hap", outer))),
      relation(
        set(testing, "hap"), set(detected, "Total", "units", suffix = "_hap"),
        \(inner, outer) named(
          !!testing := tested("hap", 18, 90, 90,
                              design_effect = effect(inner)),
          !!detected := dplyr::bind_cols(
            agents(none, 90, 90, few_departments = TRUE),
            of_type("hap", n = 90, total = 20, pooled = 1,
                    few_departments = !outer)))),
      # A NEC names an infectious agent only for its secondary BSI.
      relation(
        set(secondary, "nec"), set(detected, "Total", "units", suffix = "_nec"),
        \(inner, outer) named(
          !!secondary := followed("nec", 18, 90, 90,
                                  design_effect = effect(inner)),
          !!detected := dplyr::bind_cols(
            agents(none, 90, 90, few_departments = TRUE),
            of_type("nec", n = 90, total = 20, pooled = 1,
                    few_departments = !outer)))),
      relation(
        set(detected, "cocci", suffix = "_hap"), set(detected, "cocci"),
        \(inner, outer) named(!!detected := dplyr::bind_cols(
          agents("cocci", 20, 90, design_effect = effect(outer)),
          of_type("hap", n = 18, total = 90,
                  design_effect = effect(inner))))),
      # Without bacteria, 18 of 100 infections are without cocci as well.
      relation(
        set(detected, "bacteria", "rest"), set(detected, "cocci", "rest"),
        \(inner, outer) named(!!detected := dplyr::mutate(
          agents(c("bacteria", "cocci"), c(82, 80), 100,
                 design_effect = effect(c(inner, outer))),
          parent_id = c(NA, "bacteria")))),
      # Those with an infectious agent to which a resistance applies or that was
      # tested for it, those tested, and those found resistant.
      relation(
        members, set(detected, "cocci"),
        \(inner, outer) named(
          !!resistance := rates(0, 0, 0, 18),
          !!detected := agents("cocci", 20, 90, design_effect = effect(outer)),
          table_contributors = entry(resistance, "cocci", inner, "mrsa"))),
      relation(
        set(resistance, "mrsa|cocci", "units"), members,
        \(inner, outer) named(
          !!resistance := rates(0, 18, 10, 12, few_departments = !inner),
          table_contributors = entry(resistance, "cocci", outer, "mrsa"))),
      relation(
        set(resistance, "mrsa|cocci", "units", prefix = "tested_"), members,
        \(inner, outer) named(
          !!resistance := rates(0, 6, 4, 18, tested_few_departments = !inner),
          table_contributors = entry(resistance, "cocci", outer, "mrsa"))),
      relation(
        set(resistance, "mrsa|cocci", prefix = "tested_"),
        set(resistance, "mrsa|cocci", "units"),
        \(inner, outer) named(!!resistance := rates(
          0, 20, 18, 40, few_departments = !outer,
          tested_design_effect = effect(inner)))),
      relation(
        set(resistant, "mrsa|cocci"), set(resistance, "mrsa|cocci"),
        \(inner, outer) named(
          !!resistant := densities("mrsa", "cocci", 18,
                                   design_effect = effect(inner)),
          !!resistance := rates(20, 90, 90, 90,
                                design_effect = effect(outer)))),
      relation(
        set(resistance, "mrsa|cocci", prefix = "tested_"),
        set(completeness, "mrsa|routine"),
        \(inner, outer) named(
          !!resistance := rates(0, 90, 18, 90,
                                tested_design_effect = effect(inner)),
          !!completeness := tests("mrsa", "routine", 20, 90,
                                  design_effect = effect(outer)))),
      relation(
        set(resistance, "mrsa|cocci", "units", prefix = "tested_"),
        set(completeness, "mrsa|routine", "units"),
        \(inner, outer) named(
          !!resistance := rates(0, 1, 1, 18, tested_few_departments = !inner),
          !!completeness := tests("mrsa", "routine", 1, 20,
                                  few_departments = !outer)))),
    # A conditional row counts infectious agents resistant in another category.
    purrr::pmap(
      list(c("car", "cor"), c("if_3gcr", "if_3gcr&car"), c("3gcr", "car")),
      \(abr, cond, found) relation(
        set(completeness, paste0(abr, "|", cond), "units"),
        set(resistant, paste0(found, "|Total")),
        \(inner, outer) named(
          !!completeness := tests(abr, cond, 1, 18, few_departments = !inner),
          !!resistant := densities(found, none, 20,
                                   design_effect = effect(outer))),
        inner_told = 0)))
  for (r in relations) {
    expect_equal(rlang::exec(told_of, r$outer, !!!r$tables(TRUE, FALSE)),
                 r$outer_told, label = paste(r$outer, "by", r$inner))
    expect_equal(rlang::exec(told_of, r$inner, !!!r$tables(FALSE, TRUE)),
                 r$inner_told, label = paste(r$inner, "by", r$outer))
  }
})

# A network of 8 departments with 20 sepses: 12 associated with a central venous
# catheter, `first` in department 1, `second` in department 2, and 1 each in 4
# others, and 8 without, 5 of them in department 1 and the rest in 2 further
# departments. Department 1 has more than half of all, whose number of
# departments the reference states.
make_uneven_sepses_ds <- function(first, second) {
  department <- c(rep(1:6, c(first, second, 1L, 1L, 1L, 1L)),
                  rep(c(1L, 7L, 8L), c(5L, 1L, 2L)))
  make_clustered_calc_test_ds(
    tibble::tibble(patient_key = 1:104, department_key = rep(1:8, each = 13L),
                   patient_days = 50L, cvc_days = 20L),
    forms = tibble::tibble(
      event_type_key = "bsi", dev_ass = rep(c("1", "0"), c(12L, 8L)),
      stay = (department - 1L) * 13L +
        stats::ave(department, department, FUN = seq_along)))
}

test_that("an effect of events that lie mostly in 1 department stands where the reference tells of 5", {
  effect <- function(ref, slot, row)
    ref[[slot]]$design_effect[as.character(ref[[slot]][[1L]]) == row]
  density <- "incidence_density_rate_table"
  devices <- "dev_ass_incidence_density_rate_table"
  uneven <- calculate_reference_data(make_uneven_sepses_ds(7L, 1L),
                                     use_cache = FALSE)
  even <- calculate_reference_data(make_uneven_sepses_ds(6L, 2L),
                                   use_cache = FALSE)
  # `table_contributors` states the 8 departments with a sepsis, and with it
  # those of the kind that all 20 are of. Every infant has at most 1 sepsis.
  for (row in c("bsi", "bsi_recognized"))
    expect_equal(c(effect(uneven, density, row), effect(even, density, row)),
                 c(1.1, 1.1), label = row)
  # Nothing states the 6 with one associated with a catheter.
  expect_equal(uneven[[devices]]$n[uneven[[devices]]$dev == "cvc"], 12L)
  expect_identical(effect(uneven, devices, "cvc"), NA_real_)
  expect_equal(effect(even, devices, "cvc"), 1.1)
  for (ref in list(uneven, even))
    expect_false(any(grepl("uneven", unlist(lapply(ref, names)))))
})

# A reference table over 3 devices with an estimated effect, of which the row of
# any ventilatory support counts the infections of the other 2.
unsettled_devices <- function(inv_uneven)
  list(dev_ass_incidence_density_rate_table = tibble::tibble(
    dev = c("vs", "inv", "niv"), n = c(30L, 14L, 16L), pooled = 1,
    few_departments = FALSE, quartile_departments = 0L,
    design_effect = c(1.5, 1.3, 1.2),
    design_effect_uneven = c(TRUE, inv_uneven, TRUE),
    design_effect_rest_uneven = FALSE))

test_that("an effect that stands tells of 5 departments and lets that of a row above it stand", {
  settled <- function(inv_uneven)
    neoipcr:::.settle_network_effects(unsettled_devices(inv_uneven))[[1L]]
  expect_identical(settled(FALSE)$design_effect, c(1.5, 1.3, NA))
  expect_identical(settled(TRUE)$design_effect, rep(NA_real_, 3L))
  expect_identical(
    names(settled(TRUE)),
    setdiff(names(unsettled_devices(TRUE)[[1L]]),
            c("design_effect_uneven", "design_effect_rest_uneven")))
})

test_that("an effect that comes to stand by what is told tells in turn of the units without an event", {
  # The bacteria are found in most departments, and the units without one lie
  # evenly, so that their effect stands. This tells that at least 5 departments
  # have an infection without bacteria, and so without cocci.
  settled <- function(zero_departments)
    neoipcr:::.settle_network_effects(list(
      infectious_agent_detection_rate_per_agent_table = tibble::tibble(
        node_id = c("bacteria", "gram-positive-cocci"),
        parent_id = c(NA, "bacteria"), n = c(26L, 14L), total = 40L,
        entering_departments = c(18L, NA),
        zero_departments = c(zero_departments, NA), design_effect = c(1.2, 1.3),
        design_effect_uneven = c(TRUE, FALSE),
        design_effect_rest_uneven = c(FALSE, TRUE))))[[1L]]$design_effect
  expect_identical(settled(4L), c(1.2, 1.3))
  expect_identical(settled(14L), c(NA_real_, NA_real_))
})

test_that("a share's effect needs the units without an event told too, where 1 department has most of them", {
  settled <- function(total_n, n_departments, rest_uneven)
    neoipcr:::.settle_network_effects(list(
      secondary_bsi_rate_table = tibble::tibble(
        event_type_key = "nec", n = 14L, followup_n = total_n,
        total_n = total_n, design_effect = 1.2, design_effect_uneven = FALSE,
        design_effect_rest_uneven = rest_uneven),
      table_contributors = tibble::tibble(
        table = "secondary_bsi_rate_table", abr = NA_character_, row = "nec",
        n_departments = n_departments)))[[1L]]$design_effect
  expect_identical(settled(40L, 18L, FALSE), 1.2)
  # All 40 are followed up, in 19 departments, and 14 have a secondary BSI: at
  # least 5 departments have 1 without. In 18 departments they can be 4.
  expect_identical(settled(40L, 19L, TRUE), 1.2)
  expect_identical(settled(40L, 18L, TRUE), NA_real_)
})

test_that("what the reference withholds tells nothing", {
  # The last cells that a whole-range reference withholds, in these the row of
  # the sepses among the infections by type. It takes its entry in
  # `table_contributors` along, and no other number tells of the departments with
  # a sepsis.
  local_mocked_bindings(.withhold_usage_row_stays = \(ds, x, edition)
    withhold_cells(ds, "infectious_agent_detection_rate_per_inf_type_table",
                   keys = c(inf = "bsi")))
  effect <- function(calculate, first, second) {
    density <- calculate(make_uneven_sepses_ds(first, second),
                         use_cache = FALSE)$incidence_density_rate_table
    density$design_effect[density$inf == "bsi"]
  }
  expect_identical(effect(calculate_reference_data, 7L, 1L), NA_real_)
  # The dataset without what it withholds, for the audit, tells of them.
  expect_equal(effect(calculate_unwithheld_reference_data, 7L, 1L), 1.1)
})

test_that("the index of withheld cells names no column that the finished reference lacks", {
  # Few procedures, so that the overall surgical site infection rate is withheld
  # and with it every column of the SSIs, one by one.
  ref <- calculate_reference_data(make_calc_test_ds(), use_cache = FALSE)
  index <- ref$withheld
  parts <- index[!index$part %in% c("", neoipcr:::.withheld_removed_row_part), ]
  expect_true(any(grepl("design_effect", parts$part)))
  lacking <- !purrr::map2_lgl(parts$table, parts$part,
                              \(table, part) part %in% names(ref[[table]]))
  expect_identical(paste(parts$table, parts$part)[lacking], character())
  expect_identical(unique(index$cell), seq_len(max(index$cell)))
})

test_that("the table of surgical site infections alone tells less than the whole reference", {
  # Twelve SSIs in 6 departments, 7 of them in the first, whose number the tables
  # of the infections by type state.
  ds <- make_ssi_min_ds(rep("PAK.FC.AA", 40L), rep(1:6, c(10L, rep(6L, 5L))),
                        ssi_cases = c(1:7, 11L, 17L, 23L, 29L, 35L))
  ref <- calculate_reference_data(ds, use_cache = FALSE)
  overall <- \(tbl) unname(tbl$design_effect[tbl$row_kind == "overall"])
  expect_equal(overall(ref$ssi_rate_table), 1.1)
  alone <- get_ref_ssi_rate_table(ds)
  expect_identical(overall(alone), NA_real_)
  expect_identical(names(alone), names(ref$ssi_rate_table))
})
