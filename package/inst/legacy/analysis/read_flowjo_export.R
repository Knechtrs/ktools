# Read a FlowJo channel/scale-value export folder into one tidy table of cells.
#
# FlowJo writes one CSV per sample, one row per event and one column per parameter,
# named like "CD11c : AF647 - Area". This reads a whole export folder (optionally with
# one subfolder per acquisition date), strips the detector part of the column names,
# drops the columns that are not markers, and applies the logicle transformation with
# the same parameters the FMO thresholds were derived with.
#
# It deliberately does NOT assign donors, conditions or replicates: that mapping belongs
# to the experiment project, which knows its own plate layout and corrections.
#
# dir          folder with the exported CSVs (searched recursively by default)
# logicle      FALSE returns the raw values as exported
# w, t, m, a   logicle parameters (flowCore::logicleTransform)
# drop         columns to leave out: scatter, live/dead and time are not markers and
#              have no FMO threshold
# well_pattern first capture group = the plate well in the file name; NA where it does
#              not match
#
# Value: a tibble with one row per cell, one column per marker, plus
#   file    file name
#   folder  name of the containing folder (the acquisition date in a dated export)
#   well    plate well from the file name
#   path    full path of the file
read_flowjo_export <- function(dir,
                               pattern = "\\.csv$",
                               recursive = TRUE,
                               logicle = TRUE,
                               w = 0.5, t = 262144, m = 4.5, a = 0,
                               drop = "^(FSC|SSC|LD|Time)",
                               well_pattern = "export_[[:space:]]*([A-H][0-9]{2})") {
  if (length(dir) != 1L || !dir.exists(dir)) stop("Not a folder: ", dir)
  files <- list.files(dir, pattern = pattern, ignore.case = TRUE,
                      recursive = recursive, full.names = TRUE)
  if (!length(files)) stop("No files matching '", pattern, "' in ", dir)

  read_one <- function(f) {
    d <- utils::read.csv(f, check.names = FALSE)
    names(d) <- sub("[[:space:]]*:.*$", "", names(d))
    if (nzchar(drop)) d <- d[, !grepl(drop, names(d)), drop = FALSE]
    if (!nrow(d)) stop("No events in ", basename(f))
    d$file <- basename(f)
    d$folder <- basename(dirname(f))
    d$path <- f
    d
  }
  out <- lapply(files, read_one)

  markers <- lapply(out, function(d) setdiff(names(d), c("file", "folder", "path")))
  if (length(unique(lapply(markers, sort))) != 1L) {
    stop("The exported files do not all have the same markers. ",
         "Check the export settings; the first difference is in ",
         basename(files[[which(!duplicated(lapply(markers, sort)))[2]]]))
  }
  out <- do.call(rbind, out)
  mk <- markers[[1]]

  if (logicle) {
    if (!requireNamespace("flowCore", quietly = TRUE)) {
      stop("Package 'flowCore' is required for the logicle transformation. ",
           "Install it (Bioconductor) or call with logicle = FALSE.")
    }
    lg <- flowCore::logicleTransform(w = w, t = t, m = m, a = a)
    out[mk] <- lapply(out[mk], lg)
  }

  out$well <- sub(paste0("^.*", well_pattern, ".*$"), "\\1", out$file)
  out$well[out$well == out$file] <- NA_character_

  tibble::as_tibble(out[c(mk, "file", "folder", "well", "path")])
}
