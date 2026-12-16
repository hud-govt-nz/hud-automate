#------------------------------------------------------------------------------
# Tools from hud.keep
#------------------------------------------------------------------------------
local_props <- function (fn) {
    if (file.exists(fn) == FALSE) {
        stop(paste0(fn, " not found!"))
    }
    props <- file.info(fn)
    prop_list <- list(
        md5_hash = hex2base64(tools::md5sum(fn)),
        size = props["size"][[1]],
        mtime = lubridate::as_datetime(props["mtime"][[1]]))
    return(prop_list)
}
blob_props <- function(blob_fn, cont) {
    props <- AzureStor::get_storage_properties(cont, blob_fn)
    prop_list <- list(
        md5_hash = props["content-md5"][[1]],
        size = props["content-length"][[1]],
        mtime = lubridate::dmy_hms(props["last-modified"][[1]]))
    return(prop_list)
}
hex2base64 <- function(hex_str) {
    hex <- sapply(
        seq(1, nchar(hex_str), by = 2),
        function(x) substr(hex_str, x, x + 1))
    raw <- as.raw(strtoi(hex, 16L))
    out <- base64enc::base64encode(raw)
    return(out)
}

#' Validate target against blob
#' 
#' Validate a target file against its corresponding blob in storage.
#' 
#' @name validate_against_blob
#' @param target_name Name of the target to validate.
#' @param mode Validation mode ("simple", "normal", or "full").
#' @export
validate_against_blob <- function(target_name, mode = "simple") {
    stems <- targets::tar_meta(targets_only = TRUE)
    meta <- stems |> dplyr::filter(name == target_name)
    run_start <- stems |> dplyr::filter(name == "run_name") |> pull(time)
    local_fn <- file.path("_targets", "objects", target_name)
    blob_fn <- targets::tar_read_raw(stringr::str_glue("{target_name}_fn"))
    blob_p <- blob_props(blob_fn, hud.keep::get_container(CONTAINER_URL))

    # Was the blob modified...
    testthat::expect_lt(blob_p$mtime, meta$time, label = target_name) # ...after it was fetched?
    testthat::expect_lt(blob_p$mtime, run_start, label = target_name) # ...after the run started?

    if (mode == "normal") {
        # Has the file extension been changed?
        blob_ext <- stringr::str_extract(blob_fn, "\\.(\\w+)$", group = 1) 
        testthat::expect_equal(
            blob_ext, meta$format,
            info = stringr::str_glue("Format for '{target_name}' has been changed!"))
        # Does the hash and size match?
        local_p <- local_props(local_fn)
        testthat::expect_equal(
            local_p$md5_hash, blob_p$md5_hash,
            info = stringr::str_glue("Local md5_hash for '{target_name}' doesn't match blob!"))
        testthat::expect_equal(
            as.numeric(local_p$size), as.numeric(blob_p$size),
            info = stringr::str_glue("Local size for '{target_name}' doesn't match blob!"))
    } else if (mode == "full") {
        # Full comparison
        blob_df <- hud.keep::read_blob_data(blob_fn, CONTAINER_URL)
        local_df <- targets::tar_read_raw(target_name)
        testthat::expect_equal(local_df, blob_df, label = target_name)
    }
}

#' Compare validation summaries
#'
#' Compare the same validation summary file from two different runs
#'
#' @name compare_validation_summaries
#' @param fn Name of summary file
#' @param curr_path Output path for the base run
#' @param prev_path Output path for the run to compare against
#' @param diff_threshold Threshold for change that is considered significant
#' @export
compare_validation_summaries <- function(fn, curr_path, prev_path, diff_threshold) {
    # Get base data
    ext <- stringr::str_extract(fn, "\\.(\\w+)$", group = 1)
    if (ext %in% c("tsv", "csv")) {
        read_func <- readr::read_delim
    } else if (ext %in% c("rds")) {
        read_func <- readr::read_rds
    } else {
        stop("Unsupported file extension")
    }
    curr_data <-
        file.path(curr_path, fn) |>
        read_func() |>
        suppressMessages(readr::type_convert(guess_integer = TRUE))
    prev_data <-
        file.path(prev_path, fn) |>
        read_func() |>
        suppressMessages(readr::type_convert(guess_integer = TRUE))

    # Calculate difference
    index_cols <- curr_data |> dplyr::select(-tidyselect::where(is.numeric)) |> names()
    diff_data <-
        dplyr::left_join(
            curr_data,
            prev_data,
            by = index_cols,
            suffix = c(".curr", ".prev")) |>
        dplyr::mutate(across(
            tidyselect::ends_with(".curr"),
            function(curr_val) {
                curr_col <- cur_column()
                prev_col <- str_replace(curr_col, "\\.curr$", ".prev")
                prev_val <- get(prev_col)
                diff_val <- curr_val / prev_val - 1
                return(diff_val)
            },
            .names = "{.col}.diff")) |>
        rename_with(~ str_replace(.x, "\\.curr.diff$", ".diff"))
    
    # Identify rows/columns with changes greater than threshold
    big_changes <-
        diff_data |>
        dplyr::transmute(dplyr::across(
            tidyselect::ends_with(".diff"),
            ~ abs(.) > diff_threshold))
    change_cols <-
        big_changes |>
        dplyr::select(dplyr::where(function(x) any(x, na.rm = TRUE))) |>
        names() |>
        purrr::map(~c(
            stringr::str_replace(.x, "\\.diff$", ".curr"),
            stringr::str_replace(.x, "\\.diff$", ".prev"),
            stringr::str_replace(.x, "\\.diff$", ".diff"))) |>
        unlist()
    change_rows <-
        rowSums(big_changes, na.rm = TRUE) > 0
    changed_data <-
        diff_data[change_rows, ] |>
        dplyr::select(all_of(index_cols), all_of(change_cols))

    if (nrow(changed_data) > 0) {
        print(changed_data)
    }
    testthat::expect_equal(
        nrow(changed_data), 0,
        info = stringr::str_glue("{nrow(changed_data)} of {nrow(diff_data)} rows in current '{fn}' differs from previous run by more than {diff_threshold}!"))
}
