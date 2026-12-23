# =============================================================================
# COMPLETE WoS BIBLIOMETRIC WORKFLOW
# 1. Import, deduplication and export
# 2. Publication growth analysis and projections
# 3. Keyword-cluster sampling, coding sheet, reliability and thematic synthesis
#
# DATABASE: WEB OF SCIENCE ONLY
# DATASET: 3 files (savedrecs.txt, savedrecs-2.txt, savedrecs-3.txt)
#          39 records, 37 with visible PY, 2 truncated (Shi, So)
#          Search timespan: 2022-01-01 to 2026-12-31 (Publication Date)
#          Actual data: 2023-2026 (zero 2022 records)
#
# IMPORTANT:
# - Edit raw_input_dir and file names in Section 0 if necessary.
# - Section 3 requires M_analysis.rds and 4_1_keyword_clusters.csv
#   from your separate keyword-analysis (Part 2) workflow.
# - Includes automatic Windows virtual drive mapping (subst) to bypass the
#   260-character MAX_PATH limit on deeply nested folders, prints all plots
#   directly to the RStudio Plots pane, and exports publication-ready PNG,
#   PDF, and 600 DPI LZW-compressed TIFF growth/projection figures.
# =============================================================================


# =============================================================================
# 0. SETTINGS AND PACKAGES
# =============================================================================

# Set this to the folder containing savedrecs.txt, savedrecs-2.txt and
# savedrecs-3.txt. Use getwd() if the files are in your current R working
# directory.
raw_input_dir <- getwd()

wos_files <- c(
  "savedrecs.txt",
  "savedrecs-2.txt",
  "savedrecs-3.txt"
)

# --- Search scope (as configured in WoS) ---
search_timespan_start <- 2022L
search_timespan_end   <- 2026L

# --- Actual data range (no 2022 records found) ---
# Growth analysis starts at first populated year so CAGR is estimable.
y_start <- 2023L
y_end   <- 2026L
horizon <- 5L

# --- Documented mismatch between search scope and data ---
SCOPE_NOTE <- paste0(
  "WoS search timespan: ", search_timespan_start, "-", search_timespan_end,
  " (Publication Date). Actual indexed records: 2023-2026. ",
  "Zero records with PY=2022; growth analysis therefore begins in 2023."
)

growth_windows <- list(
  2023:2024,   # early period (10 records)
  2025:2026    # late period  (27 records)
)

# Keyword-cluster sampling settings
n_top        <- 8
n_recent     <- 3
recent_from  <- 2025
min_kw_match <- 2
keep_reviews <- TRUE

# Optional inter-coder reliability files.
# Place these files in the output folder after both coders have coded
# the same records using identical ID values.
coder1_file <- "Biblio/Coding/coder1.csv"
coder2_file <- "Biblio/Coding/coder2.csv"

required_packages <- c(
  "bibliometrix",
  "stringi",
  "ggplot2",
  "dplyr",
  "tidyr",
  "MASS"
)

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0) {
  stop(
    "Install the following packages before running this script: ",
    paste(missing_packages, collapse = ", ")
  )
}

library(bibliometrix)
library(stringi)
library(ggplot2)
library(dplyr)
library(tidyr)


# =============================================================================
# 1. INPUT VALIDATION, WINDOWS SHORT-PATH MAPPING AND OUTPUT FOLDERS
# =============================================================================

if (!dir.exists(raw_input_dir)) {
  stop("Input directory does not exist: ", raw_input_dir)
}

# Resolve the input folder to an absolute path before creating outputs.
raw_input_dir <- normalizePath(
  raw_input_dir,
  winslash = "/",
  mustWork = TRUE
)

# Bypass Windows 260-character MAX_PATH limit by mapping a virtual drive letter
# if the base directory path is longer than 120 characters.
input_dir <- raw_input_dir

if (.Platform$OS.type == "windows" && nchar(raw_input_dir) > 120L) {
  win_target <- gsub("/", "\\\\", raw_input_dir)
  for (drv in paste0(LETTERS[26:8], ":")) {
    if (!dir.exists(paste0(drv, "/"))) {
      status <- system2("subst", args = c(drv, shQuote(win_target)), stdout = FALSE, stderr = FALSE)
      if (status == 0L && dir.exists(paste0(drv, "/"))) {
        input_dir <- paste0(drv, "/")
        message("Mapped long Windows path to virtual drive ", drv, " to prevent MAX_PATH errors.")
        break
      }
    }
  }
}

setwd(input_dir)

missing_files <- wos_files[!file.exists(wos_files)]

if (length(missing_files) > 0) {
  stop(
    "WoS files not found: ",
    paste(missing_files, collapse = ", ")
  )
}

# Use absolute output paths so exports do not depend on a later
# change to the R working directory.
output_dir <- file.path(sub("/$", "", input_dir), "Biblio")

data_dir   <- file.path(output_dir, "Data")
report_dir <- file.path(output_dir, "Reports")
figure_dir <- file.path(output_dir, "Figures")
rdata_dir  <- file.path(output_dir, "R_Data")
coding_dir <- file.path(output_dir, "Coding")

for (folder in c(
  output_dir,
  data_dir,
  report_dir,
  figure_dir,
  rdata_dir,
  coding_dir
)) {
  if (!dir.exists(folder)) {
    dir.create(
      folder,
      recursive = TRUE,
      showWarnings = TRUE
    )
  }

  # Do not continue silently if Windows cannot create an output folder.
  if (!dir.exists(folder)) {
    stop(
      "Could not create required output directory: ", folder,
      "\nCheck that the parent folder exists and that you have write permission."
    )
  }
}

cat("\nActual folder:", raw_input_dir, "\n")
cat("Active working path:", input_dir, "\n")
cat("Output directory:", output_dir, "\n")
cat("Reports directory:", report_dir, "\n")


# =============================================================================
# 2. READ ORIGINAL WoS RECORDS  (BOM + truncation-tolerant)
# =============================================================================
# Retains the original WoS tagged records and cited references for VOSviewer.

read_wos_records <- function(file) {
  
  lines <- readLines(
    file,
    warn = FALSE,
    encoding = "UTF-8"
  )
  
  # Strip UTF-8 BOM from first line if present
  if (length(lines) > 0L) {
    lines[1] <- sub("^\ufeff", "", lines[1])
  }
  
  starts <- which(grepl("^PT\\s+", lines))
  ends   <- which(grepl("^ER\\s*$", lines))
  
  if (length(starts) == 0L) {
    stop("No WoS records found in: ", file)
  }
  
  # --- PATCH: tolerate a single truncated trailing record (no ER) ---
  if (length(starts) == length(ends) + 1L && tail(starts, 1) > tail(ends, 1)) {
    warning(
      "Final record in ", basename(file),
      " is truncated (no ER line); extending to end of file. ",
      "The record will be included but may have NA for PY, DI, TC, etc."
    )
    ends <- c(ends, length(lines))
  }
  
  if (length(starts) != length(ends)) {
    stop("Record boundary mismatch in: ", file)
  }
  
  if (any(starts >= ends)) {
    stop("Invalid record boundaries in: ", file)
  }
  
  if (length(starts) > 1L && any(starts[-1] <= ends[-length(ends)])) {
    stop("Overlapping or incorrectly ordered records in: ", file)
  }
  
  records <- Map(
    function(s, e) lines[s:e],
    starts,
    ends
  )
  
  header <- if (starts[1] > 1L) {
    lines[seq_len(starts[1] - 1L)]
  } else {
    character()
  }
  
  list(
    header = header,
    records = records
  )
}

wos_raw <- setNames(
  lapply(wos_files, read_wos_records),
  basename(wos_files)
)

source_counts <- vapply(
  wos_raw,
  function(x) length(x$records),
  integer(1)
)

cat("\nORIGINAL WoS RECORD COUNTS\n")
print(source_counts)


# =============================================================================
# 3. IMPORT WoS FILES INDIVIDUALLY
# =============================================================================
# Importing each file separately ensures that source tracking follows the
# corresponding file and record order rather than relying on an assumed
# combined-file ordering.

wos_imported <- lapply(
  wos_files,
  function(f) {
    convert2df(
      file = f,
      dbsource = "wos",
      format = "plaintext"
    )
  }
)

names(wos_imported) <- basename(wos_files)

for (i in seq_along(wos_imported)) {
  
  if (nrow(wos_imported[[i]]) != source_counts[i]) {
    stop(
      "Record count mismatch for ",
      basename(wos_files[i]),
      ". Original records: ",
      source_counts[i],
      "; imported records: ",
      nrow(wos_imported[[i]])
    )
  }
}

W <- bind_rows(wos_imported)

if (nrow(W) != sum(source_counts)) {
  stop("Combined WoS import count does not match the original records.")
}

required_cols <- c("DI", "TI", "AU", "PY")

missing_cols <- setdiff(required_cols, names(W))

if (length(missing_cols) > 0L) {
  stop(
    "Required WoS fields are missing: ",
    paste(missing_cols, collapse = ", ")
  )
}

cat("\nINITIAL WoS IMPORT\n")
cat("Imported records:", nrow(W), "\n")
cat("Imported variables:", ncol(W), "\n")


# =============================================================================
# 4. SOURCE TRACKING
# =============================================================================

source_map <- data.frame(
  SRC = rep(
    names(source_counts),
    times = as.integer(source_counts)
  ),
  row = unlist(
    lapply(source_counts, seq_len),
    use.names = FALSE
  ),
  stringsAsFactors = FALSE
)

if (nrow(source_map) != nrow(W)) {
  stop("Source tracking table does not match imported records.")
}


# =============================================================================
# 5. HELPER FUNCTIONS FOR DUPLICATE DETECTION
# =============================================================================

clean_doi <- function(x) {
  
  x <- tolower(trimws(as.character(x)))
  
  x <- sub(
    "^(https?://)?(dx\\.)?doi\\.org/",
    "",
    x
  )
  
  x <- sub("^doi:\\s*", "", x)
  
  x[x %in% c("", "na", "n/a")] <- NA_character_
  
  x
}


clean_key <- function(x) {
  
  x <- trimws(as.character(x))
  
  missing <- is.na(x) | !nzchar(x)
  
  x <- stringi::stri_trans_general(x, "Latin-ASCII")
  x <- gsub("[^a-z0-9]", "", tolower(x))
  
  x[missing] <- NA_character_
  
  x
}


first_author <- function(au) {
  
  au <- trimws(as.character(au))
  
  missing <- is.na(au) | !nzchar(au)
  
  au <- sub(";.*$", "", au)
  au <- sub("[,[:space:]].*$", "", au)
  au <- clean_key(au)
  
  au[missing] <- NA_character_
  
  au
}


# =============================================================================
# 6. DUPLICATE DETECTION
# =============================================================================
# Pass 1: identical DOI.
# Pass 2: identical normalised title, same first author and publication year
#         within the specified tolerance.
#
# Records are retained in their original order. This is a conservative
# automated deduplication procedure; borderline matches should be checked
# manually using the audit log.

find_duplicates <- function(
    K,
    year_tol = 1L,
    min_title_chars = 20L
) {
  
  n <- nrow(K)
  
  doi  <- clean_doi(K$DI)
  tkey <- clean_key(K$TI)
  au1  <- first_author(K$AU)
  
  py <- suppressWarnings(
    as.integer(as.character(K$PY))
  )
  
  ord <- seq_len(n)
  
  drop    <- rep(FALSE, n)
  kept_as <- rep(NA_integer_, n)
  reason  <- rep(NA_character_, n)
  
  # Pass 1: identical DOI
  doi_positions <- which(
    !is.na(doi) & duplicated(doi)
  )
  
  if (length(doi_positions) > 0L) {
    
    drop[doi_positions] <- TRUE
    
    kept_as[doi_positions] <- match(
      doi[doi_positions],
      doi
    )
    
    reason[doi_positions] <- "same DOI"
  }
  
  # Pass 2: title + year + first author
  eligible <- !drop &
    !is.na(tkey) &
    nchar(tkey) >= min_title_chars
  
  candidates <- ord[eligible]
  
  if (length(candidates) > 0L) {
    
    title_groups <- split(
      candidates,
      tkey[candidates]
    )
    
    for (g in title_groups) {
      
      if (length(g) < 2L) next
      
      kept <- g[1]
      
      if (length(g) == 1L) next
      
      for (i in g[-1]) {
        
        hit <- NA_integer_
        
        for (k in kept) {
          
          year_match <- !is.na(py[i]) &&
            !is.na(py[k]) &&
            abs(py[i] - py[k]) <= year_tol
          
          author_match <- !is.na(au1[i]) &&
            !is.na(au1[k]) &&
            au1[i] == au1[k]
          
          if (year_match && author_match) {
            hit <- k
            break
          }
        }
        
        if (is.na(hit)) {
          
          kept <- c(kept, i)
          
        } else {
          
          drop[i] <- TRUE
          kept_as[i] <- hit
          
          reason[i] <- paste(
            "same title + year(+/-",
            year_tol,
            ") + first author",
            sep = ""
          )
        }
      }
    }
  }
  
  data.frame(
    drop = drop,
    kept_as = kept_as,
    reason = reason,
    stringsAsFactors = FALSE
  )
}


K <- data.frame(
  SRC = source_map$SRC,
  row = source_map$row,
  DI = W$DI,
  TI = W$TI,
  AU = W$AU,
  PY = W$PY,
  stringsAsFactors = FALSE
)

dedup_result <- find_duplicates(K)

duplicate_rows <- which(dedup_result$drop)

cat("\nDUPLICATE DETECTION\n")
cat("Duplicates identified:", length(duplicate_rows), "\n")


# =============================================================================
# 7. DUPLICATE AUDIT LOG
# =============================================================================

if (length(duplicate_rows) > 0L) {
  
  kept_rows <- dedup_result$kept_as[duplicate_rows]
  
  dedup_log <- data.frame(
    reason = dedup_result$reason[duplicate_rows],
    
    dropped_src = K$SRC[duplicate_rows],
    dropped_row = K$row[duplicate_rows],
    dropped_doi = as.character(K$DI[duplicate_rows]),
    dropped_year = as.character(K$PY[duplicate_rows]),
    dropped_title = as.character(K$TI[duplicate_rows]),
    
    kept_src = K$SRC[kept_rows],
    kept_row = K$row[kept_rows],
    kept_doi = as.character(K$DI[kept_rows]),
    kept_title = as.character(K$TI[kept_rows]),
    
    doi_conflict =
      !is.na(clean_doi(K$DI[duplicate_rows])) &
      !is.na(clean_doi(K$DI[kept_rows])) &
      clean_doi(K$DI[duplicate_rows]) !=
      clean_doi(K$DI[kept_rows]),
    
    stringsAsFactors = FALSE
  )
  
} else {
  
  dedup_log <- data.frame(
    reason = character(),
    dropped_src = character(),
    dropped_row = integer(),
    dropped_doi = character(),
    dropped_year = character(),
    dropped_title = character(),
    kept_src = character(),
    kept_row = integer(),
    kept_doi = character(),
    kept_title = character(),
    doi_conflict = logical(),
    stringsAsFactors = FALSE
  )
  
  cat("No duplicate records identified.\n")
}


# =============================================================================
# 8. BUILD THE DEDUPLICATED WoS DATABASE
# =============================================================================

W_final <- W[
  !dedup_result$drop,
  ,
  drop = FALSE
]

WOS_final_tracking <- source_map[
  !dedup_result$drop,
  ,
  drop = FALSE
]

if (nrow(W_final) == 0L) {
  stop("Deduplication produced an empty dataset. Check the input records.")
}

stopifnot(
  nrow(W_final) == nrow(W) - length(duplicate_rows)
)

stopifnot(
  nrow(WOS_final_tracking) == nrow(W_final)
)

doi_final <- clean_doi(W_final$DI)

if (anyDuplicated(doi_final[!is.na(doi_final)]) > 0L) {
  stop("Duplicate DOI values remain after deduplication.")
}

doi_available <- sum(!is.na(doi_final))
doi_missing   <- sum(is.na(doi_final))

doi_completeness <- 100 * doi_available / nrow(W_final)

initial_records <- nrow(W)
final_records   <- nrow(W_final)
total_removed   <- length(duplicate_rows)

cat("\nFINAL WoS DATABASE\n")
cat("Original records:", initial_records, "\n")
cat("Duplicates removed:", total_removed, "\n")
cat("Final records:", final_records, "\n")
cat("Records with DOI:", doi_available, "\n")
cat("Records without DOI:", doi_missing, "\n")
cat("DOI completeness:", round(doi_completeness, 2), "%\n")


# =============================================================================
# 9. EXPORT DEDUPLICATED WoS FILE FOR VOSVIEWER
# =============================================================================
# Original WoS records are selected using the source tracking table.
# This preserves original tags and cited references.

selected_records <- list()

for (src in names(wos_raw)) {
  
  keep_rows <- WOS_final_tracking$row[
    WOS_final_tracking$SRC == src
  ]
  
  keep_rows <- sort(unique(keep_rows))
  
  if (length(keep_rows) == 0L) next
  
  original_records <- wos_raw[[src]]$records
  
  if (any(
    is.na(keep_rows) |
    keep_rows < 1L |
    keep_rows > length(original_records)
  )) {
    stop("Invalid original record positions for: ", src)
  }
  
  selected_records <- c(
    selected_records,
    original_records[keep_rows]
  )
}

wos_header <- wos_raw[[1]]$header

vosviewer_lines <- c(
  wos_header,
  unlist(selected_records, use.names = FALSE),
  "EF"
)

vosviewer_file <- file.path(
  data_dir,
  "WOS_final_VOSviewer.txt"
)

writeLines(
  vosviewer_lines,
  con = vosviewer_file,
  useBytes = TRUE
)

exported_count <- sum(
  grepl("^PT\\s+", vosviewer_lines)
)

if (exported_count != nrow(W_final)) {
  stop(
    "VOSviewer export count mismatch. Expected ",
    nrow(W_final),
    "; exported ",
    exported_count
  )
}

cat("\nVOSviewer export completed:", vosviewer_file, "\n")


# =============================================================================
# 10. EXPORT CLEANED DATABASE AND AUDIT FILES
# =============================================================================

write.csv(
  W_final,
  file.path(data_dir, "WOS_final.csv"),
  row.names = FALSE,
  na = "",
  fileEncoding = "UTF-8"
)

# The RDS is saved in R_Data. The growth analysis below reads this exact path.
saveRDS(
  W_final,
  file.path(rdata_dir, "WOS_final.rds")
)

write.csv(
  WOS_final_tracking,
  file.path(data_dir, "WOS_final_source_tracking.csv"),
  row.names = FALSE
)

saveRDS(
  WOS_final_tracking,
  file.path(rdata_dir, "WOS_final_source_tracking.rds")
)

write.csv(
  dedup_log,
  file.path(data_dir, "dedup_log.csv"),
  row.names = FALSE,
  na = ""
)

saveRDS(
  dedup_log,
  file.path(data_dir, "dedup_log.rds")
)


# =============================================================================
# 11. CITED REFERENCES DIAGNOSTIC
# =============================================================================

check_CR <- function(x, dataset_name) {
  
  fields <- intersect(
    c("CR", "CR_raw"),
    names(x)
  )
  
  if (length(fields) == 0L) {
    return(NULL)
  }
  
  result <- lapply(fields, function(v) {
    
    z <- as.character(x[[v]])
    
    missing <- is.na(z) |
      !nzchar(trimws(z)) |
      toupper(trimws(z)) == "NA"
    
    data.frame(
      Dataset = dataset_name,
      Field = v,
      Non_missing = sum(!missing),
      Missing = sum(missing),
      stringsAsFactors = FALSE
    )
  })
  
  bind_rows(result)
}

# Rebuild report_dir from the active input directory.
if (!exists("input_dir", inherits = TRUE) ||
    !dir.exists(input_dir)) {
  stop(
    "input_dir is missing or does not exist. Run Section 0/1 first, ",
    "or set input_dir to the folder containing the WoS source files."
  )
}

report_dir <- file.path(
  sub("/$", "", normalizePath(input_dir, winslash = "/", mustWork = TRUE)),
  "Biblio",
  "Reports"
)

CR_diagnostic <- check_CR(W_final, "WoS")

if (!is.null(CR_diagnostic)) {

  if (!dir.exists(report_dir)) {
    dir.create(
      report_dir,
      recursive = TRUE,
      showWarnings = TRUE
    )
  }

  if (!dir.exists(report_dir)) {
    stop(
      "The Reports directory is still unavailable.\n",
      "Attempted directory: ", report_dir, "\n",
      "Current working directory: ", getwd(), "\n",
      "Check Windows folder permissions and whether the parent path exists."
    )
  }

  diagnostic_file <- file.path(
    report_dir,
    "Cited_References_Diagnostic.csv"
  )

  utils::write.csv(
    CR_diagnostic,
    file = diagnostic_file,
    row.names = FALSE,
    na = "",
    fileEncoding = "UTF-8"
  )

  if (!file.exists(diagnostic_file)) {
    stop(
      "Diagnostic export did not create the expected file: ",
      diagnostic_file
    )
  }

  print(CR_diagnostic)

  message(
    "Cited-references diagnostic successfully saved to: ",
    normalizePath(
      diagnostic_file,
      winslash = "/",
      mustWork = TRUE
    )
  )

} else {

  message(
    "No cited-reference fields (CR or CR_raw) were found. ",
    "Diagnostic export skipped."
  )
}


# =============================================================================
# 12. RECORDS WITHOUT DOI
# =============================================================================

W_missing <- W_final[
  is.na(clean_doi(W_final$DI)),
  ,
  drop = FALSE
]

W_missing$Export_Source <- "WoS"

write.csv(
  W_missing,
  file.path(report_dir, "Missing_DOI_Records.csv"),
  row.names = FALSE,
  na = "",
  fileEncoding = "UTF-8"
)


# =============================================================================
# 13. DEDUPLICATION REPORT
# =============================================================================

duplicate_types <- table(
  factor(
    dedup_log$reason,
    levels = c(
      "same DOI",
      paste(
        "same title + year(+/-1) + first author"
      )
    )
  )
)

summary_text <- c(
  "================================================",
  "       WEB OF SCIENCE DEDUPLICATION REPORT",
  "================================================",
  "",
  paste("Input files:", paste(wos_files, collapse = ", ")),
  paste("Initial WoS records:", initial_records),
  "",
  paste("Total duplicates removed:", total_removed),
  paste("DOI duplicates:", as.integer(duplicate_types[1])),
  paste("Title-based duplicates:", as.integer(duplicate_types[2])),
  "",
  paste("Final WoS records:", final_records),
  "",
  paste("Records with DOI:", doi_available),
  paste("Records without DOI:", doi_missing),
  paste("DOI completeness:", round(doi_completeness, 2), "%"),
  "",
  paste("VOSviewer records exported:", exported_count),
  paste("VOSviewer record count check:",
        ifelse(exported_count == final_records, "PASSED", "FAILED")),
  "",
  "SCOPE",
  SCOPE_NOTE,
  "",
  "NOTE: Automated title-based matches should be checked against",
  "the duplicate audit log, especially where publication metadata",
  "may differ between WoS records.",
  "",
  "================================================",
  "END OF REPORT",
  "================================================"
)

writeLines(
  summary_text,
  file.path(report_dir, "Deduplication_Summary.txt")
)

capture.output(
  print(dedup_log),
  file = file.path(report_dir, "Duplicate_Records.txt")
)


# =============================================================================
# 14. DEDUPLICATION FIGURES
# =============================================================================

records_plot_data <- data.frame(
  Stage = factor(
    c("Before", "After"),
    levels = c("Before", "After")
  ),
  Records = c(initial_records, final_records)
)

p_dedup <- ggplot(
  records_plot_data,
  aes(x = Stage, y = Records, fill = Stage)
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = Records),
    vjust = -0.4,
    size = 4
  ) +
  labs(
    title = "WoS Records Before and After Deduplication",
    x = NULL,
    y = "Number of Records",
    fill = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    legend.position = "top"
  ) +
  expand_limits(y = max(records_plot_data$Records, 1) * 1.1)

duplicate_plot_data <- data.frame(
  Type = c(
    "Same DOI",
    "Same title + year + first author"
  ),
  Records = as.numeric(duplicate_types)
)

p_duplicates <- ggplot(
  duplicate_plot_data,
  aes(x = reorder(Type, Records), y = Records)
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = Records),
    hjust = -0.2,
    size = 4
  ) +
  coord_flip() +
  labs(
    title = "Types of Duplicates Identified in WoS",
    x = NULL,
    y = "Number of Duplicate Records"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5)
  ) +
  expand_limits(y = max(duplicate_plot_data$Records, 1) * 1.2)

doi_plot_data <- data.frame(
  DOI_Status = c("With DOI", "Without DOI"),
  Records = c(doi_available, doi_missing)
)

p_doi <- ggplot(
  doi_plot_data,
  aes(x = DOI_Status, y = Records, fill = DOI_Status)
) +
  geom_col(width = 0.6) +
  geom_text(
    aes(label = Records),
    vjust = -0.4,
    size = 4
  ) +
  labs(
    title = "DOI Completeness in the Final WoS Dataset",
    x = NULL,
    y = "Number of Records",
    fill = NULL
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.title = element_text(face = "bold", hjust = 0.5),
    legend.position = "top"
  ) +
  expand_limits(y = max(doi_plot_data$Records, 1) * 1.1)

# Display plots in RStudio Plots pane
print(p_dedup)
print(p_duplicates)
print(p_doi)

ggsave(
  filename = file.path(figure_dir, "WoS_Records_Before_After.png"),
  plot = p_dedup, width = 9, height = 6, dpi = 300, bg = "white"
)

ggsave(
  filename = file.path(figure_dir, "WoS_Duplicate_Types.png"),
  plot = p_duplicates, width = 9, height = 6, dpi = 300, bg = "white"
)

ggsave(
  filename = file.path(figure_dir, "WoS_DOI_Completeness.png"),
  plot = p_doi, width = 9, height = 6, dpi = 300, bg = "white"
)

ggsave(
  filename = file.path(figure_dir, "WoS_Records_Before_After.pdf"),
  plot = p_dedup, width = 9, height = 6
)

ggsave(
  filename = file.path(figure_dir, "WoS_Duplicate_Types.pdf"),
  plot = p_duplicates, width = 9, height = 6
)

ggsave(
  filename = file.path(figure_dir, "WoS_DOI_Completeness.pdf"),
  plot = p_doi, width = 9, height = 6
)


# =============================================================================
# 15. PUBLICATION GROWTH ANALYSIS: PREPARE ANNUAL DATA
# =============================================================================
# Uses the W_final object created above. No manual RDS selection is needed.

if (
  length(y_start) != 1L ||
  length(y_end) != 1L ||
  y_start >= y_end ||
  horizon < 0
) {
  stop("Check y_start, y_end and horizon settings.")
}

if (!"PY" %in% names(W_final)) {
  stop("Publication year field PY is missing.")
}

yr <- suppressWarnings(
  as.integer(as.character(W_final$PY))
)

excluded <- sum(
  is.na(yr) |
    yr < y_start |
    yr > y_end
)

yr_valid <- yr[
  !is.na(yr) &
    yr >= y_start &
    yr <= y_end
]

annual <- data.frame(
  year = seq.int(y_start, y_end)
)

annual$n <- as.integer(
  table(
    factor(
      yr_valid,
      levels = annual$year
    )
  )
)

annual$cum <- cumsum(annual$n)
annual$t <- annual$year - y_start

if (sum(annual$n) == 0L) {
  stop(
    "No records fall within the publication growth analysis period."
  )
}

if (any(annual$n == 0L)) {
  warning(
    "Some years have zero publications. CAGR and log-linear ",
    "growth calculations may be undefined or based only on ",
    "positive-count years."
  )
}

if (nrow(annual) < 5L) {
  warning(
    "Growth analysis spans only ", nrow(annual), " years (",
    y_start, "-", y_end, "). ",
    "CAGR and projection estimates should be interpreted with caution."
  )
}

growth_output_dir <- file.path(
  output_dir,
  "Publication_Growth"
)

growth_data_dir <- file.path(growth_output_dir, "Data")
growth_report_dir <- file.path(growth_output_dir, "Reports")
growth_figure_dir <- file.path(growth_output_dir, "Figures")

for (folder in c(
  growth_output_dir,
  growth_data_dir,
  growth_report_dir,
  growth_figure_dir
)) {
  dir.create(
    folder,
    recursive = TRUE,
    showWarnings = FALSE
  )
}

write.csv(
  annual,
  file.path(growth_data_dir, "annual_counts.csv"),
  row.names = FALSE
)

cat("\nPUBLICATION GROWTH DATA\n")
print(annual)
cat("Records excluded from period:", excluded, "\n")


# =============================================================================
# 16. GROWTH INDICATORS
# =============================================================================

cagr <- function(n0, n1, periods) {
  
  if (
    length(n0) != 1L ||
    length(n1) != 1L ||
    length(periods) != 1L ||
    !is.finite(n0) ||
    !is.finite(n1) ||
    !is.finite(periods) ||
    n0 <= 0 ||
    n1 <= 0 ||
    periods <= 0
  ) {
    return(NA_real_)
  }
  
  (n1 / n0)^(1 / periods) - 1
}

n <- annual$n
periods <- nrow(annual) - 1L

cagr_end <- cagr(
  n[1],
  tail(n, 1),
  periods
)

# Three-year averaged endpoints. The time distance between the
# midpoints of the first and last three-year windows is periods - 2.
cagr_sm <- cagr(
  mean(head(n, 3)),
  mean(tail(n, 3)),
  periods - 2
)

prev <- head(n, -1)

valid_transitions <- prev > 0

growth_rates <- diff(n)[valid_transitions] /
  prev[valid_transitions]

agr <- if (length(growth_rates) > 0L) {
  mean(growth_rates)
} else {
  NA_real_
}


# =============================================================================
# 17. LOG-LINEAR REGRESSION
# =============================================================================
# This model uses positive-count years only because log(0) is undefined.
# It is a descriptive trend model, not a count-regression model.

positive <- annual$n > 0
lm_fit <- NULL

if (sum(positive) >= 3L) {
  
  lm_fit <- lm(
    log(n) ~ t,
    data = annual[positive, ]
  )
  
  b_lm <- unname(coef(lm_fit)[["t"]])
  
  cagr_lm <- exp(b_lm) - 1
  
  lm_ci <- confint(lm_fit)["t", ]
  
  cagr_lm_ci <- exp(lm_ci) - 1
  
  doubling <- if (b_lm > 0) {
    log(2) / b_lm
  } else {
    NA_real_
  }
  
} else {
  
  b_lm <- NA_real_
  cagr_lm <- NA_real_
  cagr_lm_ci <- c(NA_real_, NA_real_)
  doubling <- NA_real_
  
  warning(
    "Insufficient positive-count years for log-linear regression."
  )
}


# =============================================================================
# 18. SUBPERIOD CAGR
# =============================================================================

win_tab <- bind_rows(
  lapply(growth_windows, function(w) {
    
    d <- annual[
      annual$year %in% w,
      ,
      drop = FALSE
    ]
    
    valid <- nrow(d) == length(w) &&
      all(diff(d$year) == 1)
    
    data.frame(
      period = paste(range(w), collapse = "-"),
      
      n_start = if (valid) d$n[1] else NA_real_,
      
      n_end = if (valid) tail(d$n, 1) else NA_real_,
      
      CAGR = if (valid) {
        cagr(
          d$n[1],
          tail(d$n, 1),
          nrow(d) - 1L
        )
      } else {
        NA_real_
      },
      
      stringsAsFactors = FALSE
    )
  })
)


# =============================================================================
# 19. GROWTH SUMMARY
# =============================================================================

growth_summary <- data.frame(
  indicator = c(
    "CAGR (endpoints)",
    "CAGR (3-year averaged endpoints)",
    "Mean annual growth rate",
    "Log-linear regression growth rate",
    "Log-linear 95% CI lower",
    "Log-linear 95% CI upper",
    "Doubling time (years)"
  ),
  value = c(
    cagr_end,
    cagr_sm,
    agr,
    cagr_lm,
    cagr_lm_ci,
    doubling
  )
)

write.csv(
  growth_summary,
  file.path(growth_report_dir, "growth_summary.csv"),
  row.names = FALSE
)

write.csv(
  win_tab,
  file.path(growth_report_dir, "growth_by_period.csv"),
  row.names = FALSE
)

print(growth_summary)
print(win_tab)


# =============================================================================
# 20. POISSON AND NEGATIVE BINOMIAL REGRESSION
# =============================================================================
# Both models are attempted where possible. The model with the lower AIC
# is selected for projections if the negative binomial model converges.
# AIC comparison is a model-selection aid, not proof that the selected
# model adequately captures temporal dependence or nonlinear trends.

pois_fit <- tryCatch(
  glm(
    n ~ t,
    family = poisson(link = "log"),
    data = annual
  ),
  error = function(e) {
    stop("Poisson regression failed: ", e$message)
  }
)

cat("\nPOISSON REGRESSION\n")
print(summary(pois_fit))

pois_beta <- unname(coef(pois_fit)[["t"]])
pois_se <- sqrt(vcov(pois_fit)["t", "t"])

pois_growth <- exp(pois_beta) - 1

pois_ci <- exp(
  pois_beta + c(-1, 1) * 1.96 * pois_se
) - 1

dispersion <- sum(
  residuals(pois_fit, type = "pearson")^2
) / df.residual(pois_fit)

cat("\nPoisson dispersion:", round(dispersion, 3), "\n")

nb_fit <- tryCatch(
  MASS::glm.nb(
    n ~ t,
    data = annual,
    control = glm.control(maxit = 100)
  ),
  error = function(e) {
    message("Negative binomial model not available: ", e$message)
    NULL
  }
)

if (!is.null(nb_fit)) {
  cat("\nNEGATIVE BINOMIAL REGRESSION\n")
  print(summary(nb_fit))
}

if (!is.null(nb_fit) && AIC(nb_fit) < AIC(pois_fit)) {
  primary_fit <- nb_fit
  primary_model <- "Negative binomial"
} else {
  primary_fit <- pois_fit
  primary_model <- "Poisson"
}

cat("\nSelected projection model:", primary_model, "\n")


# =============================================================================
# 21. MODEL COMPARISON AND GROWTH RATE ESTIMATES
# =============================================================================

pois_growth_se <- pois_se

if (!is.null(nb_fit)) {
  
  nb_beta <- unname(coef(nb_fit)[["t"]])
  nb_se <- sqrt(vcov(nb_fit)["t", "t"])
  
  nb_growth <- exp(nb_beta) - 1
  
  nb_ci <- exp(
    nb_beta + c(-1, 1) * 1.96 * nb_se
  ) - 1
  
  nb_dispersion <- sum(
    residuals(nb_fit, type = "pearson")^2
  ) / df.residual(nb_fit)
  
} else {
  
  nb_growth <- NA_real_
  nb_ci <- c(NA_real_, NA_real_)
  nb_dispersion <- NA_real_
}

model_comparison <- data.frame(
  model = c(
    "Poisson",
    if (!is.null(nb_fit)) "Negative binomial"
  ),
  AIC = c(
    AIC(pois_fit),
    if (!is.null(nb_fit)) AIC(nb_fit)
  ),
  BIC = c(
    BIC(pois_fit),
    if (!is.null(nb_fit)) BIC(nb_fit)
  ),
  Pearson_dispersion = c(
    dispersion,
    if (!is.null(nb_fit)) nb_dispersion
  )
)

regression_summary <- data.frame(
  model = c("Poisson", "Negative binomial"),
  annual_growth = c(pois_growth, nb_growth),
  CI_lower = c(pois_ci[1], nb_ci[1]),
  CI_upper = c(pois_ci[2], nb_ci[2])
)

write.csv(
  model_comparison,
  file.path(growth_report_dir, "model_comparison.csv"),
  row.names = FALSE
)

write.csv(
  regression_summary,
  file.path(growth_report_dir, "Regression_Growth_Rates.csv"),
  row.names = FALSE
)

print(model_comparison)
print(regression_summary)


# =============================================================================
# 22. EXPLORATORY CUMULATIVE EXPONENTIAL AND LOGISTIC MODELS
# =============================================================================
# These are exploratory curve descriptions only. Their extrapolations
# should not be interpreted as reliable forecasts of future publication
# behaviour without external validation.

fit_exp <- NULL
fit_log <- NULL

if (all(annual$cum > 0)) {
  
  lm_cum <- lm(
    log(cum) ~ t,
    data = annual
  )
  
  fit_exp <- tryCatch(
    nls(
      cum ~ a * exp(b * t),
      data = annual,
      start = list(
        a = exp(coef(lm_cum)[1]),
        b = coef(lm_cum)[2]
      ),
      control = nls.control(
        maxiter = 500,
        warnOnly = TRUE
      )
    ),
    error = function(e) {
      message("Cumulative exponential model failed: ", e$message)
      NULL
    }
  )
  
  fit_log <- tryCatch(
    nls(
      cum ~ SSlogis(t, Asym, xmid, scal),
      data = annual,
      control = nls.control(
        maxiter = 500,
        warnOnly = TRUE
      )
    ),
    error = function(e) {
      message("Initial logistic model failed: ", e$message)
      NULL
    }
  )
  
  if (is.null(fit_log)) {
    
    fit_log <- tryCatch(
      nls(
        cum ~ Asym / (1 + exp((xmid - t) / scal)),
        data = annual,
        start = list(
          Asym = max(annual$cum) * 2,
          xmid = median(annual$t),
          scal = max(diff(range(annual$t)) / 4, 1)
        ),
        algorithm = "port",
        lower = c(
          max(annual$cum),
          -Inf,
          1e-3
        ),
        control = nls.control(
          maxiter = 500,
          warnOnly = TRUE
        )
      ),
      error = function(e) {
        message("Alternative logistic model failed: ", e$message)
        NULL
      }
    )
  }
  
} else {
  
  message(
    "Cumulative models were skipped because cumulative counts ",
    "are not positive for all years."
  )
}

if (!is.null(fit_log)) {
  
  logistic_parameters <- coef(fit_log)
  
  K <- unname(logistic_parameters[["Asym"]])
  mid <- y_start + unname(logistic_parameters[["xmid"]])
  sc <- unname(logistic_parameters[["scal"]])
  
  cat("\nEXPLORATORY LOGISTIC MODEL\n")
  cat("Estimated asymptote:", round(K), "\n")
  cat("Estimated midpoint year:", round(mid, 1), "\n")
  cat(
    "10-90% transition span:",
    round(2 * log(9) * sc, 1),
    "years\n"
  )
}


# =============================================================================
# 23. ANNUAL PUBLICATION PROJECTIONS
# =============================================================================

future_years <- if (horizon > 0L) {
  seq.int(y_end + 1L, y_end + horizon)
} else {
  integer()
}

forecast_grid <- data.frame(
  year = c(annual$year, future_years)
)

forecast_grid$t <- forecast_grid$year - y_start

pred <- predict(
  primary_fit,
  newdata = forecast_grid,
  type = "link",
  se.fit = TRUE
)

forecast_grid$annual_fitted <- exp(pred$fit)

# These are approximate 95% confidence intervals for the expected
# annual count (mean response), not prediction intervals for future
# realised counts.
forecast_grid$annual_lower <- exp(
  pred$fit - 1.96 * pred$se.fit
)

forecast_grid$annual_upper <- exp(
  pred$fit + 1.96 * pred$se.fit
)

forecast_grid$observed <- NA_real_

historical_index <- match(
  annual$year,
  forecast_grid$year
)

forecast_grid$observed[historical_index] <- annual$n

# Historical cumulative counts remain the observed cumulative counts.
# Future cumulative projections start from the last observed cumulative
# count and add future expected annual counts.
forecast_grid$cumulative_projected <- NA_real_

forecast_grid$cumulative_projected[historical_index] <- annual$cum

if (horizon > 0L) {
  
  future_index <- which(
    forecast_grid$year > y_end
  )
  
  forecast_grid$cumulative_projected[future_index] <-
    tail(annual$cum, 1) +
    cumsum(forecast_grid$annual_fitted[future_index])
}

# Cumulative exponential and logistic curves, if successfully fitted.
if (!is.null(fit_exp)) {
  forecast_grid$cumulative_exponential <- predict(
    fit_exp,
    newdata = forecast_grid
  )
}

if (!is.null(fit_log)) {
  forecast_grid$cumulative_logistic <- predict(
    fit_log,
    newdata = forecast_grid
  )
}

write.csv(
  forecast_grid,
  file.path(growth_data_dir, "publication_projections.csv"),
  row.names = FALSE
)

print(forecast_grid)


# =============================================================================
# 24–26. PUBLICATION-READY GROWTH & PROJECTION FIGURES (PNG, PDF & 600 DPI TIFF)
# =============================================================================

has_scales <- requireNamespace("scales", quietly = TRUE)
fmt_y <- if (has_scales) {
  scales::comma
} else {
  function(x) format(x, big.mark = ",", scientific = FALSE)
}

save_pub_figure <- function(plot_obj, out_dir, base_name, width = 8.5, height = 5.2, dpi = 600) {
  print(plot_obj)

  ggsave(
    filename = file.path(out_dir, paste0(base_name, ".png")),
    plot = plot_obj,
    width = width,
    height = height,
    units = "in",
    dpi = dpi,
    bg = "white"
  )

  ggsave(
    filename = file.path(out_dir, paste0(base_name, ".pdf")),
    plot = plot_obj,
    width = width,
    height = height,
    units = "in",
    bg = "white"
  )

  ggsave(
    filename = file.path(out_dir, paste0(base_name, ".tiff")),
    plot = plot_obj,
    device = grDevices::tiff,
    compression = "lzw",
    width = width,
    height = height,
    units = "in",
    dpi = dpi,
    bg = "white"
  )
}

theme_pub <- function(base_size = 12) {
  theme_bw(base_size = base_size) +
    theme(
      plot.title = element_text(
        face = "bold",
        size = rel(1.15),
        hjust = 0,
        margin = margin(b = 4)
      ),
      plot.subtitle = element_text(
        colour = "grey30",
        size = rel(0.92),
        hjust = 0,
        margin = margin(b = 10)
      ),
      axis.title = element_text(face = "bold", size = rel(1.0)),
      axis.title.x = element_text(margin = margin(t = 8)),
      axis.title.y = element_text(margin = margin(r = 8)),
      axis.text = element_text(colour = "grey15", size = rel(0.92)),
      panel.grid.major = element_line(colour = "grey88", linewidth = 0.4),
      panel.grid.minor = element_blank(),
      panel.border = element_rect(colour = "grey35", linewidth = 0.7),
      legend.title = element_text(face = "bold", size = rel(0.95)),
      legend.text = element_text(size = rel(0.9)),
      legend.background = element_rect(fill = "white", colour = NA),
      legend.key = element_rect(fill = "white", colour = NA),
      plot.margin = margin(t = 12, r = 16, b = 10, l = 12)
    )
}

boundary_x <- y_end + 0.5
x_breaks <- seq(
  from = ceiling(y_start / 5) * 5,
  to   = max(forecast_grid$year),
  by   = 5
)
if (!(y_start %in% x_breaks)) {
  x_breaks <- sort(c(y_start, x_breaks))
}

# -----------------------------------------------------------------------------
# 24. ANNUAL PUBLICATION GROWTH FIGURE
# -----------------------------------------------------------------------------

p_annual <- ggplot() +
  geom_col(
    data = annual,
    aes(x = year, y = n),
    fill = "#B0BEC5",
    colour = "#546E7A",
    linewidth = 0.25,
    width = 0.72
  ) +
  geom_ribbon(
    data = forecast_grid,
    aes(x = year, ymin = annual_lower, ymax = annual_upper),
    fill = "#B22222",
    alpha = 0.16
  ) +
  geom_line(
    data = forecast_grid,
    aes(x = year, y = annual_fitted),
    colour = "#B22222",
    linewidth = 1.05
  ) +
  geom_vline(
    xintercept = boundary_x,
    linetype = "dashed",
    colour = "grey25",
    linewidth = 0.65
  ) +
  scale_x_continuous(breaks = x_breaks) +
  scale_y_continuous(
    labels = fmt_y,
    expand = expansion(mult = c(0, 0.06))
  ) +
  labs(
    title = "Annual Web of Science Publications and Projections",
    subtitle = paste0(
      primary_model,
      " log-link model (", y_start, "-", y_end,
      "; projected ", y_end + 1L, "-", y_end + horizon,
      ") | Shaded area: approx. 95% CI for mean annual count"
    ),
    x = "Publication Year",
    y = "Annual Publications"
  ) +
  theme_pub()

save_pub_figure(
  plot_obj = p_annual,
  out_dir = growth_figure_dir,
  base_name = "Annual_Publication_Growth",
  width = 8.5,
  height = 5.2,
  dpi = 600
)

# -----------------------------------------------------------------------------
# 25. CUMULATIVE PUBLICATION FIGURE
# -----------------------------------------------------------------------------
# No cumulative confidence ribbon is drawn. Summing annual confidence
# interval limits does not produce a valid cumulative confidence interval.

p_cumulative <- ggplot() +
  geom_line(
    data = forecast_grid,
    aes(x = year, y = cumulative_projected, colour = "Projected / Fitted"),
    linewidth = 1.1
  ) +
  geom_point(
    data = annual,
    aes(x = year, y = cum, shape = "Observed"),
    colour = "#111111",
    size = 2.1
  ) +
  geom_vline(
    xintercept = boundary_x,
    linetype = "dashed",
    colour = "grey25",
    linewidth = 0.65
  ) +
  scale_colour_manual(
    name = NULL,
    values = c("Projected / Fitted" = "#B22222")
  ) +
  scale_shape_manual(
    name = NULL,
    values = c("Observed" = 16)
  ) +
  scale_x_continuous(breaks = x_breaks) +
  scale_y_continuous(
    labels = fmt_y,
    expand = expansion(mult = c(0, 0.06))
  ) +
  labs(
    title = "Cumulative Web of Science Publications",
    subtitle = paste0(
      "Observed cumulative counts (", y_start, "-", y_end,
      ") and cumulative point projections (", y_end + 1L, "-", y_end + horizon,
      ") via ", primary_model
    ),
    x = "Publication Year",
    y = "Cumulative Publications"
  ) +
  theme_pub() +
  theme(legend.position = "top", legend.box = "horizontal")

save_pub_figure(
  plot_obj = p_cumulative,
  out_dir = growth_figure_dir,
  base_name = "Cumulative_Publication_Growth",
  width = 8.5,
  height = 5.2,
  dpi = 600
)

# -----------------------------------------------------------------------------
# 26. OPTIONAL CUMULATIVE MODEL COMPARISON FIGURE
# -----------------------------------------------------------------------------

cum_models <- intersect(
  c(
    "cumulative_exponential",
    "cumulative_logistic"
  ),
  names(forecast_grid)
)

if (length(cum_models) > 0L) {
  label_map <- c(
    cumulative_exponential = "Exponential",
    cumulative_logistic    = "Logistic"
  )

  cum_long <- forecast_grid %>%
    dplyr::select(
      year,
      dplyr::all_of(cum_models)
    ) %>%
    tidyr::pivot_longer(
      cols = dplyr::all_of(cum_models),
      names_to = "model_raw",
      values_to = "fitted"
    ) %>%
    dplyr::mutate(
      model = unname(label_map[model_raw])
    )

  p_cum_models <- ggplot() +
    geom_line(
      data = cum_long,
      aes(x = year, y = fitted, colour = model, linetype = model),
      linewidth = 1.05
    ) +
    geom_point(
      data = annual,
      aes(x = year, y = cum, shape = "Observed"),
      colour = "#111111",
      size = 2.0
    ) +
    geom_vline(
      xintercept = boundary_x,
      linetype = "dashed",
      colour = "grey25",
      linewidth = 0.65
    ) +
    scale_colour_manual(
      name = "Exploratory Model",
      values = c("Exponential" = "#D95F02", "Logistic" = "#1B7837")
    ) +
    scale_linetype_manual(
      name = "Exploratory Model",
      values = c("Exponential" = "solid", "Logistic" = "longdash")
    ) +
    scale_shape_manual(
      name = NULL,
      values = c("Observed" = 16)
    ) +
    scale_x_continuous(breaks = x_breaks) +
    scale_y_continuous(
      labels = fmt_y,
      expand = expansion(mult = c(0, 0.06))
    ) +
    labs(
      title = "Exploratory Cumulative Growth Models",
      subtitle = paste0(
        "Descriptive curve fits (", y_start, "-", y_end,
        ") and exploratory extrapolation (", y_end + 1L, "-", y_end + horizon, ")"
      ),
      x = "Publication Year",
      y = "Cumulative Publications"
    ) +
    theme_pub() +
    theme(legend.position = "right")

  save_pub_figure(
    plot_obj = p_cum_models,
    out_dir = growth_figure_dir,
    base_name = "Cumulative_Model_Comparison",
    width = 8.8,
    height = 5.2,
    dpi = 600
  )
}


# =============================================================================
# 27. REGRESSION DIAGNOSTICS
# =============================================================================

png(
  file.path(growth_figure_dir, "Poisson_Diagnostics.png"),
  width = 1800,
  height = 1800,
  res = 200
)

par(mfrow = c(2, 2))
plot(pois_fit)
dev.off()

if (!is.null(nb_fit)) {
  
  png(
    file.path(growth_figure_dir, "Negative_Binomial_Diagnostics.png"),
    width = 1800,
    height = 1800,
    res = 200
  )
  
  par(mfrow = c(2, 2))
  plot(nb_fit)
  dev.off()
}

diagnostics <- data.frame(
  year = annual$year,
  observed = annual$n,
  poisson_fitted = fitted(pois_fit),
  poisson_pearson = residuals(pois_fit, type = "pearson"),
  poisson_deviance = residuals(pois_fit, type = "deviance")
)

if (!is.null(nb_fit)) {
  
  diagnostics$nb_fitted <- fitted(nb_fit)
  
  diagnostics$nb_pearson <- residuals(
    nb_fit,
    type = "pearson"
  )
}

write.csv(
  diagnostics,
  file.path(growth_report_dir, "Regression_Diagnostics.csv"),
  row.names = FALSE
)


# =============================================================================
# 28. PUBLICATION GROWTH SUMMARY REPORT
# =============================================================================

fmt_pct <- function(x) {
  if (length(x) == 0L || is.na(x) || !is.finite(x)) {
    return("Not estimable")
  }
  paste0(round(100 * x, 2), "%")
}

fmt_num <- function(x, digits = 2) {
  if (length(x) == 0L || is.na(x) || !is.finite(x)) {
    return("Not estimable")
  }
  as.character(round(x, digits))
}

projected_last_annual <- if (horizon > 0L) {
  tail(forecast_grid$annual_fitted, 1)
} else {
  NA_real_
}

projected_last_cumulative <- tail(
  forecast_grid$cumulative_projected,
  1
)

growth_summary_text <- c(
  "====================================================",
  "       WoS PUBLICATION GROWTH ANALYSIS",
  "====================================================",
  "",
  paste("Source: Web of Science"),
  paste("Analysis period:", y_start, "-", y_end),
  paste("Projection horizon:", horizon, "years"),
  paste("Publications in analysis period:", sum(annual$n)),
  paste("Records excluded from period:", excluded),
  "",
  "SCOPE",
  SCOPE_NOTE,
  "",
  "GROWTH INDICATORS",
  paste("Endpoint CAGR:", fmt_pct(cagr_end)),
  paste("Smoothed CAGR:", fmt_pct(cagr_sm)),
  paste("Mean annual growth:", fmt_pct(agr)),
  paste("Log-linear growth:", fmt_pct(cagr_lm)),
  paste("Doubling time:", fmt_num(doubling), "years"),
  "",
  "COUNT REGRESSION",
  paste("Poisson annual growth:", fmt_pct(pois_growth)),
  paste("Poisson dispersion:", fmt_num(dispersion)),
  paste("Primary projection model:", primary_model),
  "",
  "PROJECTIONS",
  paste("Last observed year:", y_end),
  paste("Last projected year:", y_end + horizon),
  paste("Projected annual publications:", fmt_num(projected_last_annual, 0)),
  paste("Projected cumulative publications:", fmt_num(projected_last_cumulative, 0)),
  "",
  "INTERPRETATION NOTE",
  "Annual confidence intervals refer to the expected annual count,",
  "not prediction intervals for realised future counts.",
  "Cumulative projections are point projections; no cumulative",
  "confidence interval is reported.",
  "",
  "====================================================",
  "END OF REPORT",
  "===================================================="
)

writeLines(
  growth_summary_text,
  file.path(growth_report_dir, "Publication_Growth_Summary.txt")
)


# =============================================================================
# 29. KEYWORD-CLUSTER SAMPLING AND CODING SHEET
# =============================================================================
# Requires the outputs of your separate Part 2 keyword-analysis workflow:
#
#   Biblio/R_Data/M_analysis.rds
#   Biblio/Data/4_1_keyword_clusters.csv
#
# If your Part 2 workflow saves these files elsewhere, change the paths below.
#
# IMPORTANT:
# This creates a purposive, bibliometric-guided sample for detailed coding.
# It does NOT replace systematic screening of all records against eligibility
# criteria. Report the sampling procedure separately from the review inclusion
# process.

M_file <- file.path(rdata_dir, "M_analysis.rds")

kc_file <- file.path(data_dir, "4_1_keyword_clusters.csv")

if (file.exists(M_file) && file.exists(kc_file)) {
  
  cat("\nKEYWORD-CLUSTER CODING WORKFLOW\n")
  
  M <- readRDS(M_file)
  
  kc <- read.csv(
    kc_file,
    stringsAsFactors = FALSE,
    check.names = FALSE
  )
  
  if (!is.data.frame(M) || nrow(M) == 0L) {
    stop("M_analysis.rds is not a non-empty data frame.")
  }
  
  required_M <- c(
    "DE", "PY", "TC", "AU", "TI", "SO", "DT", "DI", "AB"
  )
  
  missing_M <- setdiff(required_M, names(M))
  
  if (length(missing_M) > 0L) {
    stop(
      "M_analysis.rds is missing required fields: ",
      paste(missing_M, collapse = ", ")
    )
  }
  
  required_kc <- c("vertex", "cluster")
  
  missing_kc <- setdiff(required_kc, names(kc))
  
  if (length(missing_kc) > 0L) {
    stop(
      "Keyword-cluster file is missing required columns: ",
      paste(missing_kc, collapse = ", ")
    )
  }
  
  kc$vertex <- toupper(trimws(as.character(kc$vertex)))
  kc$cluster <- trimws(as.character(kc$cluster))
  
  kc <- kc[
    !is.na(kc$vertex) &
      nzchar(kc$vertex) &
      !is.na(kc$cluster) &
      nzchar(kc$cluster),
    ,
    drop = FALSE
  ]
  
  if (anyDuplicated(kc$vertex) > 0L) {
    stop(
      "Duplicate keyword vertices found in the cluster file. ",
      "Resolve these before assigning papers to clusters."
    )
  }
  
  M$.id <- seq_len(nrow(M))
  
  # Convert keyword strings to clean keyword vectors.
  doc_kw <- strsplit(
    ifelse(is.na(M$DE), "", as.character(M$DE)),
    ";",
    fixed = TRUE
  )
  
  # Select the lowest cluster ID in a tie.
  sort_cluster_ids <- function(x) {
    
    x <- unique(as.character(x))
    
    numeric_x <- suppressWarnings(as.numeric(x))
    
    if (all(!is.na(numeric_x))) {
      x[order(numeric_x)]
    } else {
      sort(x)
    }
  }
  
  cluster_of <- function(kws) {
    
    kws <- toupper(trimws(kws))
    kws <- kws[!is.na(kws) & nzchar(kws)]
    kws <- unique(kws)
    
    matched_cluster <- kc$cluster[
      match(kws, kc$vertex)
    ]
    
    matched_cluster <- matched_cluster[
      !is.na(matched_cluster)
    ]
    
    n_matched <- length(matched_cluster)
    
    if (n_matched < min_kw_match) {
      return(c(NA_character_, as.character(n_matched)))
    }
    
    cluster_counts <- table(matched_cluster)
    
    winners <- names(cluster_counts)[
      cluster_counts == max(cluster_counts)
    ]
    
    selected_cluster <- sort_cluster_ids(winners)[1]
    
    c(
      selected_cluster,
      as.character(n_matched)
    )
  }
  
  cluster_results <- lapply(doc_kw, cluster_of)
  
  M$CLUSTER <- vapply(
    cluster_results,
    `[`,
    character(1),
    1
  )
  
  M$KW_MATCHED <- as.integer(
    vapply(
      cluster_results,
      `[`,
      character(1),
      2
    )
  )
  
  cat(
    "Papers assigned to a keyword cluster:",
    sum(!is.na(M$CLUSTER)),
    "of",
    nrow(M),
    "\n"
  )
  
  print(table(M$CLUSTER, useNA = "ifany"))
  
  
  # ---------------------------------------------------------------------------
  # 29.1 AGE-NORMALISED CITATION RANKING
  # ---------------------------------------------------------------------------
  # The ranking is within the available WoS dataset. It is not a cross-database
  # comparison because this workflow uses WoS only.
  
  yr_now <- as.integer(format(Sys.Date(), "%Y"))
  
  M$PY_n <- suppressWarnings(
    as.integer(as.character(M$PY))
  )
  
  M$TC_n <- suppressWarnings(
    as.numeric(as.character(M$TC))
  )
  
  M$TC_n[is.na(M$TC_n) | M$TC_n < 0] <- 0
  
  M$TCperYear <- M$TC_n /
    pmax(yr_now - M$PY_n + 1, 1)
  
  # All records originate from WoS in this workflow.
  M$SRC_DB <- "WoS"
  
  M$PCTL <- NA_real_
  
  valid_citation <- is.finite(M$TCperYear)
  
  if (any(valid_citation)) {
    
    M$PCTL[valid_citation] <- rank(
      -M$TCperYear[valid_citation],
      ties.method = "min"
    ) / sum(valid_citation)
  }
  
  # Lower PCTL means a stronger age-normalised citation rank.
  
  
  # ---------------------------------------------------------------------------
  # 29.2 SELECT PAPERS PER CLUSTER
  # ---------------------------------------------------------------------------
  
  pick_cluster_papers <- function(d) {
    
    d <- d[
      order(
        is.na(d$PCTL),
        d$PCTL,
        -ifelse(is.na(d$PY_n), -Inf, d$PY_n),
        d$.id
      ),
      ,
      drop = FALSE
    ]
    
    # Top age-normalised citation papers.
    top <- head(d, n_top)
    
    # Recent papers, excluding those already selected as top-cited.
    recent_candidates <- d[
      !is.na(d$PY_n) &
        d$PY_n >= recent_from &
        !(d$.id %in% top$.id),
      ,
      drop = FALSE
    ]
    
    rec <- head(recent_candidates, n_recent)
    
    used <- c(top$.id, rec$.id)
    
    # Include review papers if requested, without duplicating selected papers.
    if (keep_reviews) {
      
      review_rows <- grepl(
        "REVIEW",
        toupper(ifelse(is.na(d$DT), "", as.character(d$DT)))
      )
      
      rev <- d[
        review_rows & !(d$.id %in% used),
        ,
        drop = FALSE
      ]
      
    } else {
      
      rev <- d[0, , drop = FALSE]
    }
    
    pieces <- list()
    
    if (nrow(top) > 0L) {
      top$SELECTED_AS <- "top-cited (age-normalised)"
      pieces[[length(pieces) + 1L]] <- top
    }
    
    if (nrow(rec) > 0L) {
      rec$SELECTED_AS <- "recent"
      pieces[[length(pieces) + 1L]] <- rec
    }
    
    if (nrow(rev) > 0L) {
      rev$SELECTED_AS <- "review"
      pieces[[length(pieces) + 1L]] <- rev
    }
    
    if (length(pieces) == 0L) {
      return(d[0, , drop = FALSE])
    }
    
    bind_rows(pieces)
  }
  
  assigned <- M[
    !is.na(M$CLUSTER),
    ,
    drop = FALSE
  ]
  
  if (nrow(assigned) == 0L) {
    
    sample_df <- assigned
    
  } else {
    
    sample_list <- lapply(
      split(assigned, assigned$CLUSTER),
      pick_cluster_papers
    )
    
    sample_df <- bind_rows(sample_list)
  }
  
  if (nrow(sample_df) == 0L) {
    
    warning(
      "No papers were selected for the coding sheet. ",
      "Check cluster assignments and sampling settings."
    )
    
  } else {
    
    # Stable, unique coding IDs.
    sample_df <- sample_df %>%
      arrange(CLUSTER, SELECTED_AS, .id)
    
    sample_df$CODING_ID <- sprintf(
      "C%s_%03d",
      sample_df$CLUSTER,
      ave(
        seq_len(nrow(sample_df)),
        sample_df$CLUSTER,
        FUN = seq_along
      )
    )
    
    first_au <- sub(
      ";.*$",
      "",
      ifelse(is.na(sample_df$AU), "", as.character(sample_df$AU))
    )
    
    # -------------------------------------------------------------------------
    # 29.3 BUILD CODING SHEET
    # -------------------------------------------------------------------------
    
    sheet <- data.frame(
      ID = sample_df$CODING_ID,
      CLUSTER = sample_df$CLUSTER,
      SELECTED_AS = sample_df$SELECTED_AS,
      FIRST_AUTHOR = first_au,
      YEAR = sample_df$PY_n,
      TITLE = sample_df$TI,
      JOURNAL = sample_df$SO,
      DOC_TYPE = sample_df$DT,
      DOI = sample_df$DI,
      CITATIONS = sample_df$TC_n,
      CITES_PER_YEAR = round(sample_df$TCperYear, 2),
      DATABASE = sample_df$SRC_DB,
      ABSTRACT = sample_df$AB,
      
      FULLTEXT_FOUND = "",
      INCLUDE_IN_SYNTHESIS = "",
      
      STUDY_TYPE = "",
      COUNTRY_REGION = "",
      DATA_AND_SAMPLE = "",
      METHODS = "",
      THEORY_FRAMEWORK = "",
      FOCUS_RQ = "",
      MAIN_FINDINGS = "",
      KEY_NUMBERS = "",
      AUTHOR_STATED_LIMITATIONS = "",
      GAPS_IDENTIFIED = "",
      QUALITY_NOTE = "",
      THEME_CODE_1 = "",
      THEME_CODE_2 = "",
      CODER = "",
      DATE_CODED = "",
      NOTES = "",
      
      stringsAsFactors = FALSE
    )
    
    coding_file <- file.path(
      coding_dir,
      "5_coding_sheet.csv"
    )
    
    write.csv(
      sheet,
      coding_file,
      row.names = FALSE,
      na = "",
      fileEncoding = "UTF-8"
    )
    
    # Remove missing and blank DOIs before exporting.
    doi_for_zotero <- unique(
      trimws(as.character(sheet$DOI))
    )
    
    doi_for_zotero <- doi_for_zotero[
      !is.na(doi_for_zotero) &
        nzchar(doi_for_zotero)
    ]
    
    writeLines(
      doi_for_zotero,
      file.path(coding_dir, "5_dois_for_zotero.txt"),
      useBytes = TRUE
    )
    
    saveRDS(
      M,
      file.path(rdata_dir, "M_with_keyword_clusters.rds")
    )
    
    write.csv(
      sample_df,
      file.path(data_dir, "5_selected_papers_by_cluster.csv"),
      row.names = FALSE,
      na = "",
      fileEncoding = "UTF-8"
    )
    
    cat("\nCODING SHEET\n")
    cat("Selected papers:", nrow(sheet), "\n")
    cat(
      "Selected papers without DOI:",
      sum(is.na(sheet$DOI) | !nzchar(trimws(as.character(sheet$DOI)))),
      "\n"
    )
    cat("Coding sheet:", coding_file, "\n")
    
    print(
      table(
        sheet$CLUSTER,
        sheet$SELECTED_AS
      )
    )
  }
  
  
  # ---------------------------------------------------------------------------
  # 29.4 BIBLIOGRAPHIC COUPLING (OPTIONAL)
  # ---------------------------------------------------------------------------
  # This saves the networkPlot result itself. It does not assume that
  # networkPlot() always returns a cluster_res element: return structures
  # can differ by bibliometrix version.
  
  W_elig_file <- file.path(
    rdata_dir,
    "W_elig.rds"
  )
  
  if (file.exists(W_elig_file)) {
    
    tryCatch({
      
      W_elig <- readRDS(W_elig_file)
      
      if (!"CR" %in% names(W_elig)) {
        stop("W_elig does not contain the cited references field CR.")
      }
      
      BC <- biblioNetwork(
        W_elig,
        analysis = "coupling",
        network = "references",
        sep = ";"
      )
      
      bc_result <- networkPlot(
        BC,
        n = 100,
        type = "auto",
        size = TRUE,
        remove.multiple = FALSE,
        Title = "Bibliographic Coupling Clusters",
        verbose = FALSE
      )
      
      saveRDS(
        bc_result,
        file.path(rdata_dir, "5_bibliographic_coupling_network_result.rds")
      )
      
      if (
        is.list(bc_result) &&
        "cluster_res" %in% names(bc_result)
      ) {
        
        write.csv(
          bc_result$cluster_res,
          file.path(data_dir, "5_coupling_clusters_for_sampling.csv"),
          row.names = FALSE
        )
        
      } else {
        
        message(
          "Bibliographic coupling ran, but the returned object did not ",
          "contain cluster_res. The complete result was saved as an RDS ",
          "for inspection."
        )
      }
      
    }, error = function(e) {
      
      message(
        "Bibliographic coupling was skipped: ",
        conditionMessage(e)
      )
    })
    
  } else {
    
    message(
      "W_elig.rds not found. Bibliographic coupling was skipped."
    )
  }
  
  
  # ---------------------------------------------------------------------------
  # 29.5 INTER-CODER RELIABILITY FUNCTION
  # ---------------------------------------------------------------------------
  # Both coders must code the same records and use identical ID values.
  # Cohen's kappa is calculated for nominal categorical codes.
  # Missing or blank paired codes are excluded separately for each variable.
  
  reliability <- function(
    file1,
    file2,
    cols = c(
      "STUDY_TYPE",
      "THEME_CODE_1",
      "INCLUDE_IN_SYNTHESIS"
    )
  ) {
    
    if (!requireNamespace("irr", quietly = TRUE)) {
      stop("Install the irr package to calculate Cohen's kappa.")
    }
    
    a <- read.csv(
      file1,
      stringsAsFactors = FALSE,
      na.strings = c("", "NA")
    )
    
    b <- read.csv(
      file2,
      stringsAsFactors = FALSE,
      na.strings = c("", "NA")
    )
    
    required <- c("ID", cols)
    
    if (!all(required %in% names(a))) {
      stop("Coder 1 file is missing one or more required columns.")
    }
    
    if (!all(required %in% names(b))) {
      stop("Coder 2 file is missing one or more required columns.")
    }
    
    if (anyDuplicated(a$ID) || anyDuplicated(b$ID)) {
      stop("Duplicate IDs found in one or both coder files.")
    }
    
    merged <- merge(
      a[, required, drop = FALSE],
      b[, required, drop = FALSE],
      by = "ID",
      suffixes = c("_1", "_2")
    )
    
    if (nrow(merged) == 0L) {
      stop("No matching IDs between coder files.")
    }
    
    results <- lapply(cols, function(cn) {
      
      x <- trimws(as.character(merged[[paste0(cn, "_1")]]))
      y <- trimws(as.character(merged[[paste0(cn, "_2")]]))
      
      valid <- !is.na(x) &
        !is.na(y) &
        nzchar(x) &
        nzchar(y)
      
      x <- x[valid]
      y <- y[valid]
      
      n_valid <- length(x)
      
      if (n_valid == 0L) {
        
        return(data.frame(
          code = cn,
          n_paired = 0L,
          percent_agreement = NA_real_,
          cohen_kappa = NA_real_,
          stringsAsFactors = FALSE
        ))
      }
      
      agreement <- mean(x == y) * 100
      
      # Use a common factor level set for both coders.
      common_levels <- sort(unique(c(x, y)))
      
      x_factor <- factor(x, levels = common_levels)
      y_factor <- factor(y, levels = common_levels)
      
      kappa_value <- tryCatch({
        
        if (length(common_levels) < 2L) {
          NA_real_
        } else {
          irr::kappa2(
            data.frame(x_factor, y_factor),
            weight = "unweighted"
          )$value
        }
        
      }, error = function(e) {
        NA_real_
      })
      
      data.frame(
        code = cn,
        n_paired = n_valid,
        percent_agreement = round(agreement, 1),
        cohen_kappa = round(kappa_value, 3),
        stringsAsFactors = FALSE
      )
    })
    
    bind_rows(results)
  }
  
  
  # Run reliability automatically if both coder files exist.
  if (
    file.exists(coder1_file) &&
    file.exists(coder2_file)
  ) {
    
    reliability_results <- reliability(
      coder1_file,
      coder2_file
    )
    
    write.csv(
      reliability_results,
      file.path(report_dir, "5_intercoder_reliability.csv"),
      row.names = FALSE
    )
    
    print(reliability_results)
    
  } else {
    
    message(
      "Inter-coder reliability not calculated. Place both completed ",
      "coder files at the configured paths to run it."
    )
  }
  
  
  # ---------------------------------------------------------------------------
  # 29.6 THEMATIC SYNTHESIS MATRIX
  # ---------------------------------------------------------------------------
  # Run this after completing the coding sheet and saving it as:
  # Biblio/Coding/5_coding_sheet_CODED.csv
  #
  # Both theme columns are used. Each paper-theme combination is counted once.
  # The synthesis matrix is based on papers marked Y for inclusion.
  
  coded_file <- file.path(
    coding_dir,
    "5_coding_sheet_CODED.csv"
  )
  
  if (file.exists(coded_file)) {
    
    coded <- read.csv(
      coded_file,
      stringsAsFactors = FALSE,
      na.strings = c("", "NA"),
      check.names = FALSE
    )
    
    required_coded <- c(
      "ID",
      "CLUSTER",
      "INCLUDE_IN_SYNTHESIS",
      "THEME_CODE_1",
      "THEME_CODE_2"
    )
    
    missing_coded <- setdiff(
      required_coded,
      names(coded)
    )
    
    if (length(missing_coded) > 0L) {
      stop(
        "Coded sheet is missing columns: ",
        paste(missing_coded, collapse = ", ")
      )
    }
    
    coded$INCLUDE_IN_SYNTHESIS <- toupper(
      trimws(as.character(coded$INCLUDE_IN_SYNTHESIS))
    )
    
    included <- coded %>%
      filter(INCLUDE_IN_SYNTHESIS == "Y")
    
    theme_long <- included %>%
      select(
        ID,
        CLUSTER,
        THEME_CODE_1,
        THEME_CODE_2
      ) %>%
      pivot_longer(
        cols = c(THEME_CODE_1, THEME_CODE_2),
        names_to = "theme_field",
        values_to = "theme"
      ) %>%
      mutate(
        theme = trimws(as.character(theme))
      ) %>%
      filter(
        !is.na(theme),
        nzchar(theme)
      ) %>%
      distinct(ID, CLUSTER, theme)
    
    if (nrow(theme_long) > 0L) {
      
      synthesis_counts <- theme_long %>%
        count(CLUSTER, theme, name = "n_papers") %>%
        arrange(CLUSTER, desc(n_papers), theme)
      
      synthesis_matrix <- synthesis_counts %>%
        pivot_wider(
          names_from = theme,
          values_from = n_papers,
          values_fill = 0
        )
      
      write.csv(
        synthesis_counts,
        file.path(data_dir, "5_synthesis_long.csv"),
        row.names = FALSE
      )
      
      write.csv(
        synthesis_matrix,
        file.path(data_dir, "5_synthesis_matrix.csv"),
        row.names = FALSE
      )
      
      # Paper counts per cluster after inclusion decisions.
      cluster_inclusion_counts <- included %>%
        count(CLUSTER, name = "included_papers")
      
      write.csv(
        cluster_inclusion_counts,
        file.path(data_dir, "5_included_papers_by_cluster.csv"),
        row.names = FALSE
      )
      
      print(synthesis_counts)
      
    } else {
      
      message(
        "No theme codes found among papers marked Y for inclusion."
      )
    }
    
  } else {
    
    message(
      "Coded synthesis file not found. The synthesis matrix will be ",
      "created when 5_coding_sheet_CODED.csv is available."
    )
  }
  
  
} else {
  
  message(
    "\nKEYWORD-CLUSTER SECTION SKIPPED.\n",
    "Required files not found:\n",
    M_file, "\n",
    kc_file, "\n",
    "Run your separate Part 2 keyword-analysis workflow, then rerun ",
    "this script to generate the coding sheet and synthesis outputs."
  )
}


# =============================================================================
# 30. FINAL WORKFLOW SUMMARY
# =============================================================================

real_output_dir <- file.path(raw_input_dir, "Biblio")

final_summary <- c(
  "====================================================",
  "       COMPLETE WoS BIBLIOMETRIC WORKFLOW",
  "====================================================",
  "",
  paste("Input files:", paste(wos_files, collapse = ", ")),
  paste("Initial WoS records:", initial_records),
  paste("Duplicates removed:", total_removed),
  paste("Final WoS records:", final_records),
  paste("Records with DOI:", doi_available),
  paste("Records without DOI:", doi_missing),
  paste("DOI completeness:", round(doi_completeness, 2), "%"),
  "",
  "SCOPE",
  SCOPE_NOTE,
  "",
  paste("Publication analysis period:", y_start, "-", y_end),
  paste("Publications in analysis period:", sum(annual$n)),
  paste("Records excluded from growth period:", excluded),
  paste("Endpoint CAGR:", fmt_pct(cagr_end)),
  paste("Selected projection model:", primary_model),
  paste("Projection horizon:", horizon, "years"),
  "",
  paste("VOSviewer export:", file.path(real_output_dir, "Data", "WOS_final_VOSviewer.txt")),
  paste("Main RDS database:", file.path(real_output_dir, "R_Data", "WOS_final.rds")),
  "",
  "Main output folders:",
  paste("-", file.path(real_output_dir, "Data")),
  paste("-", file.path(real_output_dir, "Reports")),
  paste("-", file.path(real_output_dir, "Figures")),
  paste("-", file.path(real_output_dir, "R_Data")),
  paste("-", file.path(real_output_dir, "Coding")),
  "",
  "====================================================",
  "END OF WORKFLOW",
  "===================================================="
)

writeLines(
  final_summary,
  file.path(report_dir, "Complete_Workflow_Summary.txt")
)

cat("\n")
cat(paste(final_summary, collapse = "\n"))
cat("\n\nWorkflow completed.\n")

if (.Platform$OS.type == "windows") {
  setwd(raw_input_dir)
  if (grepl("^[A-Z]:/$", input_dir)) {
    drv <- sub("/$", "", input_dir)
    system2("subst", args = c(drv, "/D"), stdout = FALSE, stderr = FALSE)
  }
  shell.exec(normalizePath(real_output_dir))
}

# =============================================================================
# END OF SCRIPT
# =============================================================================