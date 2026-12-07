#' @title Build deterministic, informative, filesystem-safe directory paths
#'
#' @description
#' Converts a one-row data frame or named list of run parameters (`iter`) into a
#' clean, human-readable relative path. Short simple values stay directly
#' readable (e.g. `var_exp-Progressor`), while long or complex values (lists,
#' vectors, functions) are concisely slugified and suffixed with a deterministic
#' short hash so paths remain bounded, collision-free, and safe under parallel
#' execution (unlike sequential `v1`/`v2` counters).
#'
#' @param iter One-row data frame/tibble or named list of parameters.
#' @param max_segment Integer. Maximum length of each path segment before
#'   truncating and appending a short hash. Default `48L`.
#' @param hash_len Integer. Number of hex characters in the deterministic hash
#'   suffix when needed. Default `8L`.
#' @param sep Character. Separator between parameter name and value. Default `"-"`.
#'
#' @return A single character string giving the relative directory path.
#' @export
pipeline_dir_slug <- function(iter,
                              max_segment = 48L,
                              hash_len = 8L,
                              sep = "-") {
  if (is.data.frame(iter)) {
    if (nrow(iter) != 1L) {
      stop("`iter` data frame must have exactly 1 row.", call. = FALSE)
    }
    iter <- as.list(iter)
  }
  if (!is.list(iter) || is.null(names(iter)) || any(!nzchar(names(iter)))) {
    stop("`iter` must be a named list or 1-row data frame.", call. = FALSE)
  }

  segments <- vapply(
    names(iter),
    function(nm) {
      .format_slug_segment(
        nm = nm,
        val = iter[[nm]],
        max_segment = max_segment,
        hash_len = hash_len,
        sep = sep
      )
    },
    character(1)
  )
  do.call(file.path, as.list(unname(segments)))
}

#' @title Register a run directory in a human-readable index next to run folders
#'
#' @description
#' Writes/updates `RUN_INDEX.csv` and `RUN_INDEX.md` inside `dir_base` so every
#' directory has a concise, browsable description right alongside it, and
#' downstream reports can look up paths via `pipeline_index_find()`.
#'
#' @param dir_base Character. Base directory holding run subdirectories.
#' @param dir_run Character. Path to the run directory (relative to `dir_base`
#'   or absolute).
#' @param iter One-row data frame or named list of parameters for this run.
#'
#' @return Invisibly returns the updated index data frame.
#' @export
pipeline_index_register <- function(dir_base, dir_run, iter) {
  if (!dir.exists(dir_base)) {
    dir.create(dir_base, recursive = TRUE, showWarnings = FALSE)
  }
  if (is.data.frame(iter)) {
    if (nrow(iter) != 1L) {
      stop("`iter` data frame must have exactly 1 row.", call. = FALSE)
    }
    iter <- as.list(iter)
  }

  base_norm <- normalizePath(dir_base, winslash = "/", mustWork = FALSE)
  run_norm <- normalizePath(dir_run, winslash = "/", mustWork = FALSE)
  dir_rel <- if (startsWith(run_norm, paste0(base_norm, "/"))) {
    substr(run_norm, nchar(base_norm) + 2L, nchar(run_norm))
  } else {
    dir_run
  }

  flat_vals <- vapply(iter, .describe_value, character(1))
  desc <- paste(paste0(names(flat_vals), "=", flat_vals), collapse = "; ")
  new_row <- data.frame(
    dir_rel = dir_rel,
    description = desc,
    stringsAsFactors = FALSE
  )
  for (nm in names(flat_vals)) {
    new_row[[nm]] <- unname(flat_vals[[nm]])
  }

  csv_path <- file.path(dir_base, "RUN_INDEX.csv")
  if (file.exists(csv_path)) {
    existing <- utils::read.csv(csv_path, stringsAsFactors = FALSE, check.names = FALSE)
    all_cols <- union(names(existing), names(new_row))
    for (col in setdiff(all_cols, names(existing))) existing[[col]] <- NA_character_
    for (col in setdiff(all_cols, names(new_row))) new_row[[col]] <- NA_character_
    existing <- existing[existing$dir_rel != dir_rel, all_cols, drop = FALSE]
    idx <- rbind(existing, new_row[, all_cols, drop = FALSE])
  } else {
    idx <- new_row
  }
  idx <- idx[order(idx$dir_rel), , drop = FALSE]
  rownames(idx) <- NULL

  .write_atomic_text(
    utils::capture.output(utils::write.csv(idx, row.names = FALSE)),
    csv_path
  )
  .write_index_md(idx, file.path(dir_base, "RUN_INDEX.md"))
  invisible(idx)
}

#' @title Look up run directories by parameter values from `RUN_INDEX.csv`
#'
#' @param dir_base Character. Base directory containing `RUN_INDEX.csv`.
#' @param ... Named parameter filters (exact string match on recorded values).
#' @param full_path Logical. If `TRUE` (default), return paths joined to `dir_base`.
#'
#' @return Character vector of matching directory paths.
#' @export
pipeline_index_find <- function(dir_base, ..., full_path = TRUE) {
  csv_path <- file.path(dir_base, "RUN_INDEX.csv")
  if (!file.exists(csv_path)) {
    stop("No RUN_INDEX.csv found in: ", dir_base, call. = FALSE)
  }
  idx <- utils::read.csv(csv_path, stringsAsFactors = FALSE, check.names = FALSE)
  filters <- list(...)
  keep <- rep(TRUE, nrow(idx))
  for (nm in names(filters)) {
    if (!nm %in% names(idx)) {
      return(character())
    }
    target <- .describe_value(filters[[nm]])
    keep <- keep & !is.na(idx[[nm]]) & (as.character(idx[[nm]]) == target)
  }
  matched <- idx$dir_rel[keep]
  if (isTRUE(full_path) && length(matched)) {
    return(file.path(dir_base, matched))
  }
  matched
}

# Internal helpers -------------------------------------------------------------

.sanitize_slug <- function(x) {
  x <- gsub("[^A-Za-z0-9._-]+", "_", x)
  x <- gsub("_+", "_", x)
  gsub("^[_.-]+|[_.-]+$", "", x)
}

.short_hash <- function(val, hash_len = 8L) {
  tmp <- tempfile("pl-hash-")
  on.exit(unlink(tmp), add = TRUE)
  writeBin(serialize(val, NULL, version = 3L), tmp)
  substr(unname(tools::md5sum(tmp)), 1L, hash_len)
}

.describe_value <- function(val) {
  if (is.list(val) && length(val) == 1L && is.null(names(val))) {
    val <- val[[1L]]
  }
  if (is.null(val)) return("NULL")
  if (is.atomic(val) && length(val) == 1L) {
    if (is.na(val)) return("NA")
    return(as.character(val))
  }
  if (is.atomic(val)) {
    return(paste(as.character(val), collapse = ","))
  }
  paste(trimws(deparse(val, width.cutoff = 500L)), collapse = " ")
}

.format_slug_segment <- function(nm, val, max_segment = 48L, hash_len = 8L, sep = "-") {
  # Unwrap single-element list-column cells from tibbles
  raw_val <- if (is.list(val) && length(val) == 1L && is.null(names(val))) val[[1L]] else val
  is_simple_scalar <- is.atomic(raw_val) && length(raw_val) == 1L
  desc <- .describe_value(raw_val)
  nm_clean <- .sanitize_slug(nm)
  val_clean <- .sanitize_slug(desc)
  if (!nzchar(val_clean)) val_clean <- "val"

  candidate <- paste0(nm_clean, sep, val_clean)
  needs_hash <- !is_simple_scalar || nchar(candidate) > max_segment || !identical(desc, val_clean)

  if (!needs_hash) {
    return(candidate)
  }
  h <- .short_hash(raw_val, hash_len = hash_len)
  max_prefix <- max(1L, max_segment - hash_len - 1L)
  prefix <- substr(candidate, 1L, max_prefix)
  prefix <- gsub("[_.-]+$", "", prefix)
  paste0(prefix, "_", h)
}

.write_atomic_text <- function(lines, path) {
  tmp <- tempfile(pattern = ".pl-idx-", tmpdir = dirname(path))
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  writeLines(lines, tmp)
  if (!file.rename(tmp, path)) {
    stop("Failed to write index file: ", path, call. = FALSE)
  }
  invisible(path)
}

.write_index_md <- function(idx, path) {
  header <- c(
    "# Pipeline Run Directory Index",
    "",
    "| Directory | Description |",
    "| --- | --- |"
  )
  rows <- sprintf("| `%s` | %s |", idx$dir_rel, gsub("\\|", "\\\\|", idx$description))
  .write_atomic_text(c(header, rows), path)
}
