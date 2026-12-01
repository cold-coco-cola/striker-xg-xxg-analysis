# Pure metadata & schema inspection for local .rds datasets (no modeling or analysis)

suppressWarnings({
  data_root <- file.path(getwd(), "data")
})

inspect_dir <- function(subdir, detail_fn = NULL) {
  dir_path <- file.path(data_root, subdir)
  cat("\n============================================================\n")
  cat("DIR:", dir_path, "\n")
  if (!dir.exists(dir_path)) {
    cat("  [NOT FOUND]\n")
    return(invisible(NULL))
  }
  files <- sort(list.files(dir_path, pattern = "\\.rds$", full.names = TRUE))
  cat("  RDS file count:", length(files), "\n")
  total_mb <- sum(file.info(files)$size, na.rm = TRUE) / (1024^2)
  cat(sprintf("  Total size: %.2f MB\n", total_mb))

  for (f in files) {
    sz_mb <- file.info(f)$size / (1024^2)
    obj <- tryCatch(readRDS(f), error = function(e) e)
    if (inherits(obj, "error")) {
      cat(sprintf("  [ERROR] %s: %s\n", basename(f), obj$message))
      next
    }
    cls <- paste(class(obj), collapse = "/")
    if (is.data.frame(obj)) {
      cat(sprintf("\n  -- %s (%.2f MB) | class=%s | nrow=%d | ncol=%d --\n",
                  basename(f), sz_mb, cls, nrow(obj), ncol(obj)))
      col_types <- vapply(obj, function(col) paste(class(col), collapse = "/"), character(1))
      cat("     Columns:", paste(sprintf("%s (%s)", names(obj), col_types), collapse = ", "), "\n")
      if (!is.null(detail_fn)) {
        detail_fn(obj, basename(f))
      }
    } else {
      cat(sprintf("\n  -- %s (%.2f MB) | class=%s | length=%d --\n",
                  basename(f), sz_mb, cls, length(obj)))
      cat("     Names:", paste(head(names(obj), 30), collapse = ", "), "\n")
    }
  }
}

print_distinct <- function(df, cols, max_vals = 30) {
  for (col in intersect(cols, names(df))) {
    vals <- sort(unique(as.character(df[[col]])))
    vals <- vals[!is.na(vals)]
    if (length(vals) > max_vals) {
      cat(sprintf("     Distinct %s (%d): %s ... %s\n",
                  col, length(vals), paste(head(vals, 5), collapse = ", "), paste(tail(vals, 5), collapse = ", ")))
    } else {
      cat(sprintf("     Distinct %s (%d): %s\n", col, length(vals), paste(vals, collapse = ", ")))
    }
  }
}

understat_detail <- function(df, fname) {
  print_distinct(df, c("league", "season", "year"))
  for (dt_col in intersect(c("date"), names(df))) {
    d_chr <- as.character(df[[dt_col]])
    d_chr <- d_chr[!is.na(d_chr) & nzchar(d_chr)]
    if (length(d_chr) > 0) {
      cat(sprintf("     Date range: %s to %s\n", min(d_chr), max(d_chr)))
    }
  }
  for (coord in intersect(c("X", "Y"), names(df))) {
    v <- suppressWarnings(as.numeric(df[[coord]]))
    v <- v[!is.na(v)]
    if (length(v) > 0) {
      cat(sprintf("     Range %s: [%.4f, %.4f]\n", coord, min(v), max(v)))
    }
  }
}

fbref_detail <- function(df, fname) {
  print_distinct(df, c("Season_End_Year", "Comp", "Gender", "Country"))
}

fotmob_detail <- function(df, fname) {
  print_distinct(df, c("league_id", "league_name", "parent_league_id", "season", "match_date_time_utc"))
  for (col in names(df)) {
    if (is.list(df[[col]])) {
      non_null <- Filter(function(x) !is.null(x) && length(x) > 0, df[[col]])
      if (length(non_null) > 0) {
        sample_el <- non_null[[1]]
        if (is.data.frame(sample_el)) {
          cat(sprintf("     List-col '%s' sample df (%d x %d): %s\n",
                      col, nrow(sample_el), ncol(sample_el), paste(names(sample_el), collapse = ", ")))
        } else if (is.list(sample_el)) {
          cat(sprintf("     List-col '%s' sample list keys: %s\n",
                      col, paste(head(names(sample_el), 30), collapse = ", ")))
        }
      }
    }
  }
}

inspect_dir("understat_shots", understat_detail)
inspect_dir("fbref_big5_season", fbref_detail)
inspect_dir("fotmob_match_details", fotmob_detail)
cat("\n[RDS METADATA INSPECTION COMPLETE]\n")
