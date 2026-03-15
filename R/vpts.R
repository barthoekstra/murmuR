#' Load and regularise vertical profile time series (vpts)
#'
#' Reads raw bioRad VP files for the given `radar`, `years`, and `seasons`,
#' merges them into a regularised `vpts` object (1-hour timestep), applies the
#' standard VVP quality filter (`sd_vvp_threshold = 1`), and saves the result
#' to `data/vpts/<radar>/<radar>_<year>_<season>.RDS`.
#'
#' Already-written files are skipped unless `overwrite = TRUE`.
#'
#' @param radar Character string radar code, e.g. `"nlhrw"`.
#' @param years Integer vector of years to process.
#' @param seasons Character vector of seasons (`"autumn"`, `"spring"`, or
#'   both). Defaults to `c("autumn", "spring")`.
#' @param overwrite Logical. If `TRUE`, re-process and overwrite existing
#'   output files. Defaults to `FALSE`.
#'
#' @return A named list of paths to the written RDS files (invisibly).
#'
#' @export
load_vpts <- function(
  radar,
  years,
  seasons   = c("autumn", "spring"),
  overwrite = FALSE
) {
  assertthat::assert_that(
    is.character(radar), length(radar) == 1L,
    is.numeric(years),
    is.character(seasons), all(seasons %in% c("autumn", "spring"))
  )

  written <- list()

  progressr::with_progress({
    combos <- expand.grid(year = years, season = seasons, stringsAsFactors = FALSE)
    p      <- progressr::progressor(nrow(combos))

    for (i in seq_len(nrow(combos))) {
      year   <- combos$year[[i]]
      season <- combos$season[[i]]

      file_out <- murmuR_path(glue::glue("vpts/{radar}/{radar}_{year}_{season}.RDS"))
      if (file.exists(file_out) && !overwrite) {
        p(glue::glue("Skipping {radar} {year} {season} (exists)"))
        written[[glue::glue("{radar}_{year}_{season}")]] <- file_out
        next
      }

      dir.create(dirname(file_out), recursive = TRUE, showWarnings = FALSE)

      mons     <- months_seasons[[season]]
      mon_dirs <- murmuR_path(
        glue::glue("vertical-profiles/{radar}/{year}/{sprintf('%02d', mons)}")
      )

      vp_files <- unlist(lapply(mon_dirs, function(d) {
        list.files(d, recursive = TRUE, full.names = TRUE)
      }))

      if (length(vp_files) == 0L) {
        message(glue::glue("No VP files found for {radar} {year} {season} -- skipping"))
        p()
        next
      }

      vps <- future.apply::future_lapply(
        vp_files,
        bioRad::read_vpfiles,
        future.seed = TRUE
      )

      vpts_obj <- bioRad::bind_into_vpts(vps)
      vpts_obj <- bioRad::regularize_vpts(vpts_obj)
      bioRad::sd_vvp_threshold(vpts_obj) <- 1

      saveRDS(vpts_obj, file_out)
      written[[glue::glue("{radar}_{year}_{season}")]] <- file_out
      p(glue::glue("{radar} {year} {season}"))
    }
  })

  invisible(written)
}
