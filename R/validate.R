#' Validate run time
#'
#' Check that this is a normal run, and that all targets are fresh (i.e.
#' Ran after run_name, which indicates they were invalidated beforehand
#' and that the project started with a clean slate.
#' @name validate_run
#' @param targ_meta Metadata from `tar_meta(targets_only = TRUE)`, with filtering
#' @export
validate_run_times <- function(targ_meta) {
    message("\033[32mValidating run times...\033[0m")
    testthat::test_that("Run started with a clean slate", {
        run_start <- targ_meta |> filter(name == "run_name") |> pull(time)
        expect_identical(tar_read(run_name), as.Date(run_start)) # run_name is a normal run name (i.e. Not a special run)
        expect_all_true(targ_meta$time >= run_start) # All tasks were invalidated before run_name
    })
}

#' Validate database sources
#'
#' Check that database sources are up-to-date (i.e. that we are not pulling
#' from stale databases).
#' @name validate_db_sources
#' @param targ_names Names of targets to check
#' @param min_freshness Minimum freshness of database sources (default: 4 weeks)
#' @export
validate_db_sources <- function(targ_names, min_freshness = weeks(4)) {
    message("\033[32mValidating database sources...\033[0m")
    testthat::test_that("Database sources are up-to-date", {
        db_sources <- 
            targ_names |>
            map(function(targ_name) {
                tar_read_raw(targ_name) |>
                    rename_with(tolower) |>
                    summarise(
                        name = targ_name,
                        last_loaded = max(start_date, na.rm = TRUE))
            }) |>
            bind_rows()

        message("\033[1;32m=====  Database sources  =====\033[0m")
        print(db_sources)

        expect_all_true(
            db_sources$last_loaded > run_name - min_freshness) # Databases should be up-to-date at run time
    })
}

#' Validate summaries
#'
#' Check that summaries are consistent with previous run.
#' @name validate_summaries
#' @param targ_files List of target files to check
#' @param prev_run_name Name of previous run to compare against
#' @param curr_run_name Name of current run (default: "current")
#' @param diff_threshold Threshold for differences (default: 0.05)
#' @export
validate_summaries <- function(targ_files, prev_run_name, curr_run_name = "current", diff_threshold = 0.05) {
    curr_path <- file.path("outputs", curr_run_name)
    prev_path <- str_glue("{PROJECT_NAME}/outputs/{prev_run_name}")   
    message(str_glue(
        "\033[32mValidating '{curr_run_name}' summaries against '{prev_run_name}'...\033[0m"))

    testthat::test_that("Summaries are consistent with previous run", {
        map(targ_files, function(fn) {
            # Read files
            curr_df <-
                file.path(curr_path, fn) |>
                readr::read_delim()
            prev_df <-
                str_glue("{prev_path}/{fn}") |>
                hud.keep::read_blob_data(CONTAINER_URL)

            # Make long comparison table
            index_cols <-
                curr_df |>
                select(1, where(~ !is.numeric(.))) |>
                colnames()
            diff_df <-
                full_join(
                    curr_df |> pivot_longer(-all_of(index_cols)),
                    prev_df |> pivot_longer(-all_of(index_cols)),
                    by = c(index_cols, "name"),
                    suffix = c(".curr", ".prev")) |>
                mutate(change = case_when(
                    value.curr == 0 & value.prev == 0 ~ 0,
                    TRUE ~ value.curr / value.prev - 1))

            # Only show values that are different
            print(str_glue("\033[1;32m=====   {fn}   =====\033[0m")) # Coloured white
            significant_diff_df <-
                diff_df |>
                filter(abs(change) > diff_threshold)
            print(significant_diff_df)

            expect_all_true(
                abs(diff_df$change) < diff_threshold) # Changes should be less than threshold
        })
    })
}
