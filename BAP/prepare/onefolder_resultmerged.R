# ============================================================
# Copy all *_resultmerged.mat files into the CT folder
# ============================================================

# 1. Define source and destination paths
src <- "X:/PostVent/single_site"
dest <- file.path(src, "CT")

# 2. Check if source folder exists
if (!dir.exists(src)) {
  stop("Source folder does not exist: ", src)
}

# 3. Create destination folder if it does not exist
if (!dir.exists(dest)) {
  dir.create(dest, recursive = TRUE)
}

# 4. Find all matching files recursively
files <- list.files(
  path = src,
  pattern = "_resultsmerged\\.mat$",
  recursive = TRUE,
  full.names = TRUE,
  ignore.case = TRUE
)

# 5. Exclude files already in the destination folder
files <- files[!startsWith(files, paste0(dest, "/"))]

cat("Total matching files found:", length(files), "\n\n")

# 6. Copy files into the destination folder
success <- logical(length(files))

for (i in seq_along(files)) {
  
  success[i] <- file.copy(
    from = files[i],
    to = file.path(dest, basename(files[i])),
    overwrite = FALSE
  )
  
  if (success[i]) {
    cat("[COPIED]", basename(files[i]), "\n")
  } else {
    cat("[SKIPPED/FAILED]", files[i], "\n")
  }
}

# 7. Print summary
cat("\n========================================\n")
cat("Copy completed\n")
cat("========================================\n")
cat("Total files found:       ", length(files), "\n")
cat("Successfully copied:     ", sum(success), "\n")
cat("Skipped or failed:       ", sum(!success), "\n")
cat("Destination folder:      ", dest, "\n")
cat("========================================\n")

# 8. Report skipped or failed files
if (any(!success)) {
  cat("\nSkipped or failed files:\n")
  print(files[!success])
}