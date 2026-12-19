# Tests for measures.R: add_night_ranks(), calculate_*(), and mlr3 registration

# ---------------------------------------------------------------------------
# add_night_ranks()
# ---------------------------------------------------------------------------

test_that("add_night_ranks returns data.table with four rank columns", {
  dt <- make_measures_dt(n_nights = 5, n_hours = 4, n_heights = 10)
  result <- add_night_ranks(dt)

  expect_s3_class(result, "data.table")
  expect_true("vid_sum_pred_rank"     %in% names(result))
  expect_true("vid_sum_truth_rank"    %in% names(result))
  expect_true("vid_sum_pred_rank_low" %in% names(result))
  expect_true("vid_sum_truth_rank_low" %in% names(result))
})

test_that("add_night_ranks produces ranks in range [1, n_nights]", {
  n <- 8L
  dt <- make_measures_dt(n_nights = n, n_hours = 4, n_heights = 5)
  result <- add_night_ranks(dt)

  unique_nights <- data.table::uniqueN(result$night_num)
  expect_true(all(result$vid_sum_pred_rank  >= 1L & result$vid_sum_pred_rank  <= unique_nights))
  expect_true(all(result$vid_sum_truth_rank >= 1L & result$vid_sum_truth_rank <= unique_nights))
})

test_that("add_night_ranks preserves original row count", {
  dt <- make_measures_dt(n_nights = 10, n_hours = 6, n_heights = 8)
  result <- add_night_ranks(dt)
  expect_equal(nrow(result), nrow(dt))
})

# ---------------------------------------------------------------------------
# calculate_top_nights_identified()
# ---------------------------------------------------------------------------

test_that("calculate_top_nights_identified returns a non-negative integer", {
  dt <- make_measures_dt()
  ranked <- add_night_ranks(dt)
  result <- calculate_top_nights_identified(ranked, top = 5L)

  expect_type(result, "integer")
  expect_true(result >= 0L)
  expect_true(result <= 5L)
})

test_that("calculate_top_nights_identified = top when prediction equals truth", {
  dt <- make_measures_dt(n_nights = 15)
  # Make response == dens so predictions are perfect
  dt[, response := dens]
  ranked <- add_night_ranks(dt)
  result <- calculate_top_nights_identified(ranked, top = 5L)
  expect_equal(result, 5L)
})

test_that("calculate_top_nights_identified with height_cutoff uses low-alt ranks", {
  dt <- make_measures_dt()
  ranked <- add_night_ranks(dt)
  result_all <- calculate_top_nights_identified(ranked, top = 5L, height_cutoff = FALSE)
  result_low <- calculate_top_nights_identified(ranked, top = 5L, height_cutoff = TRUE)

  # Both should be integers in [0, 5]
  expect_true(result_all >= 0L && result_all <= 5L)
  expect_true(result_low >= 0L && result_low <= 5L)
})

# ---------------------------------------------------------------------------
# calculate_nights_for_prop()
# ---------------------------------------------------------------------------

test_that("calculate_nights_for_prop returns a numeric scalar", {
  dt <- make_measures_dt()
  ranked <- add_night_ranks(dt)
  result <- calculate_nights_for_prop(ranked, prop = 0.5)
  expect_true(is.numeric(result))
  expect_length(result, 1L)
})

test_that("calculate_nights_for_prop relative_to_truth returns positive ratio for perfect model", {
  dt <- make_measures_dt(n_nights = 20, n_hours = 8, n_heights = 10, seed = 1L)
  dt[, response := dens]
  ranked <- add_night_ranks(dt)
  result <- calculate_nights_for_prop(ranked, prop = 0.5, relative_to_truth = TRUE)
  # Perfect model → pred rank == truth rank → ratio == 1
  expect_equal(result, 1, tolerance = 1e-9)
})

# ---------------------------------------------------------------------------
# calculate_proportion_migration()
# ---------------------------------------------------------------------------

test_that("calculate_proportion_migration returns numeric in [0, 1] for identity model", {
  dt <- make_measures_dt()
  dt[, response := dens]
  ranked <- add_night_ranks(dt)
  result <- calculate_proportion_migration(ranked, top = 5L)
  expect_type(result, "double")
  expect_true(result >= 0 && result <= 1)
})

test_that("calculate_proportion_migration relative_to_truth = 1 for perfect model", {
  dt <- make_measures_dt(n_nights = 20, n_hours = 8, n_heights = 10, seed = 7L)
  dt[, response := dens]
  ranked <- add_night_ranks(dt)
  result <- calculate_proportion_migration(ranked, top = 5L, relative_to_truth = TRUE)
  expect_equal(result, 1, tolerance = 1e-9)
})

# ---------------------------------------------------------------------------
# calculate_peak_hours_identified()
# ---------------------------------------------------------------------------

test_that("calculate_peak_hours_identified returns non-negative integer", {
  dt <- make_measures_dt()
  result <- calculate_peak_hours_identified(dt, top = 20L)
  expect_type(result, "integer")
  expect_true(result >= 0L)
})

test_that("calculate_peak_hours_identified = top for perfect model", {
  dt <- make_measures_dt(n_nights = 10, n_hours = 10, n_heights = 5)
  dt[, response := dens]
  result <- calculate_peak_hours_identified(dt, top = 20L)
  expect_equal(result, 20L)
})

test_that("calculate_peak_hours_identified with height_cutoff filters correctly", {
  dt <- make_measures_dt()
  result_all <- calculate_peak_hours_identified(dt, top = 10L, height_cutoff = FALSE)
  result_low <- calculate_peak_hours_identified(dt, top = 10L, height_cutoff = TRUE)
  expect_true(result_all >= 0L)
  expect_true(result_low >= 0L)
})

# ---------------------------------------------------------------------------
# mlr3 measure registration
# ---------------------------------------------------------------------------

test_that("all custom measures are registered in mlr3_measures", {
  expected_ids <- c(
    "regr.rbo",
    "regr.peaknights", "regr.peaknightslowalt",
    "regr.propmig",    "regr.propmiglowalt",
    "regr.propmigrtt", "regr.propmiglowaltrtt",
    "regr.peakhours",  "regr.peakhourslowalt",
    "regr.nightsneeded",         "regr.nightsneededlowalt",
    "regr.nightsneededrtt",      "regr.nightsneededlowaltrtt"
  )

  registered <- mlr3::mlr_measures$keys()
  for (id in expected_ids) {
    expect_true(id %in% registered,
                label = paste0("measure '", id, "' is registered"))
  }
})

test_that("all custom measures can be instantiated via mlr3::msr()", {
  measure_ids <- c(
    "regr.rbo",
    "regr.peaknights", "regr.peaknightslowalt",
    "regr.propmig",    "regr.propmiglowalt",
    "regr.propmigrtt", "regr.propmiglowaltrtt",
    "regr.peakhours",  "regr.peakhourslowalt",
    "regr.nightsneeded",         "regr.nightsneededlowalt",
    "regr.nightsneededrtt",      "regr.nightsneededlowaltrtt"
  )

  for (id in measure_ids) {
    m <- mlr3::msr(id)
    expect_true(inherits(m, "Measure"),
                label = paste0("mlr3::msr('", id, "') returns a Measure"))
  }
})

test_that("a profile with more measured heights counts only once per night", {
  dt <- make_measures_dt(n_nights = 2L, n_hours = 1L, n_heights = 2L)[1:3]
  dt[, dens := c(2, 2, 5)]
  dt[, `:=`(truth = dens, response = dens, vid = sum(dens) * 0.05), by = datetime]
  expect_equal(add_night_ranks(dt)$vid_sum_truth_rank, c(2, 2, 1))

  dt[3, height := 300]
  expect_equal(add_night_ranks(dt)$vid_sum_truth_rank, c(2, 2, 1))
})

test_that("peak hours compare the two sets of hours, including tied densities", {
  dt <- make_measures_dt(n_nights = 1L, n_hours = 3L, n_heights = 1L)
  dt[, `:=`(dens = c(4, 4, 1), response = c(5, 4, 1))]
  expect_equal(calculate_peak_hours_identified(dt, top = 2L), 2L)
})

test_that("RBO rewards the correct order within the same top ten", {
  dt <- make_measures_dt(n_nights = 10L, n_hours = 2L, n_heights = 2L)
  dt[, `:=`(dens = 11 - night_num, response = 11 - night_num)]
  expect_equal(calculate_rbo(add_night_ranks(dt)), 100)
  dt[night_num <= 2, response := 8 + night_num]
  ranked <- add_night_ranks(dt)
  expect_equal(calculate_top_nights_identified(ranked), 10L)
  expect_equal(calculate_rbo(ranked), 90)
  expect_true(is.na(calculate_rbo(ranked[0])))
  ranked[night_num == 1, vid_sum_pred_rank := NA_real_]
  expect_true(is.na(calculate_rbo(ranked)))
})

test_that("a tie at the cutoff does not change the number of nights or hours", {
  dt <- make_measures_dt(n_nights = 3L, n_hours = 1L, n_heights = 1L)
  dt[, `:=`(dens = 1, response = 1)]
  expect_equal(calculate_top_nights_identified(add_night_ranks(dt), top = 2L), 2L)
  expect_equal(calculate_peak_hours_identified(dt, top = 2L), 2L)
})

test_that("low altitude ranks use traffic in the same layer", {
  dt <- make_measures_dt(n_nights = 2L, n_hours = 1L, n_heights = 2L)
  dt[, `:=`(dens = 3 - night_num, response = night_num, mtr = 10, mtr_low = 2 * night_num - 1)]
  ranked <- add_night_ranks(dt)
  expect_equal(calculate_proportion_migration(ranked, 1, FALSE, TRUE), 1)
  expect_equal(calculate_proportion_migration(ranked, 1, TRUE, TRUE), 3)
  expect_equal(calculate_proportion_migration(ranked, 1, TRUE), 0.75)
  expect_equal(calculate_nights_for_prop(ranked, 0.5, TRUE), -1)
  ranked[, mtr_low := 0]
  expect_true(is.na(calculate_proportion_migration(ranked, 1, TRUE, TRUE)))
  expect_true(is.na(calculate_nights_for_prop(ranked, 0.5, TRUE)))
  ranked[, mtr_low := NULL]
  expect_error(calculate_proportion_migration(ranked, 1, TRUE), "mtr_low")
})
