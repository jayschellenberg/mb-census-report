# run_report.R
# Edit the `regions` list below, then source this file to produce the Excel.
#
#   source("run_report.R")
#
# Region spec format — a named list per region. Each region is itself a list
# of geography_level -> character vector of Census geography IDs. cancensus
# will sum the components into a single aggregated row.
#
# Geography levels (most common):
#   PR  = Province              (e.g. "46" for Manitoba)
#   CMA = Census Metro Area     (e.g. "46602" for Winnipeg CMA — PR prefix + 3-digit CMA)
#   CSD = Census Subdivision    (e.g. "4611040" for City of Winnipeg,
#                                      "4602044" for Steinbach)
#   CT  = Census Tract          (7-digit CMA + decimal)
#   DA  = Dissemination Area    (8-digit)
#
# Find IDs with the built-in helper (run after source()ing below):
#   find_region("Winnipeg")               # all levels matching "Winnipeg"
#   find_region("Winnipeg", level = "CMA")
#   find_region("Steinbach", level = "CSD")
#   find_region("^Hanover$", level = "CSD")   # exact name match via regex
# Returns a table of: level | id | name | pop — copy the `id` into your spec.
#
# Example (name = Sheet/header label, body = geography spec):
#
#   regions <- list(
#     `Steinbach`        = list(CSD = "4602044"),
#     `City of Winnipeg` = list(CSD = "4611040"),
#     `Manitoba`         = list(PR  = "46")
#   )
#
# Combine geography levels to build a custom study area; cancensus unions them:
#
#   regions <- list(
#     `Niverville + RM of Hanover` = list(CSD = c("4602046","4602041")),
#     `City of Winnipeg`           = list(CSD = "4611040"),
#     `Manitoba`                   = list(PR  = "46")
#   )
#
# The FIRST region in the list is used for the Trends sheet (one region,
# four censuses). All regions appear on the Demographics sheet (2021 only).

# Set working directory to this file's folder.
# RStudio: via rstudioapi. Rscript: from `--file=`, so the CLI at the bottom
# can be invoked from any cwd — census_report.R sources its siblings relatively.
if (interactive() && requireNamespace("rstudioapi", quietly = TRUE)) {
  tryCatch(setwd(dirname(rstudioapi::getActiveDocumentContext()$path)),
           error = function(e) NULL)
} else {
  .self <- sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE))
  if (length(.self) == 1L && nzchar(dirname(.self))) setwd(dirname(.self))
}
source("census_report.R")

# ---- Edit below for each report -------------------------------------------

regions <- list(
  `RM of Springfield` = list(CSD = "4612047"),
  `Winnipeg CMA`      = list(CMA = "46602"),
  `Manitoba`          = list(PR  = "46")
)

output_file <- sprintf("Census_Report_%s_2021-%s.xlsx",
                       gsub("[^A-Za-z0-9]+", "_", names(regions)[1]),
                       format(Sys.Date(), "%Y%m"))

# ---- Command-line overrides (optional) -------------------------------------
#
# Sourcing this file ignores everything in this block and uses the list above,
# exactly as before. It engages only when arguments are passed under Rscript:
#
#   Rscript run_report.R --city "Steinbach" --out "D:/Jobs/123/sources/public/R.xlsx"
#   Rscript run_report.R --csd 4612047 --name "RM of Springfield" --out "..."
#
#   --city  <name>   resolve a MANITOBA CSD by name (errors rather than guessing)
#   --csd   <id>     use this CSD id directly, skipping name resolution
#   --name  <label>  sheet/header label (default: the region's census name)
#   --out   <path>   output .xlsx. Default: the generated name above, written
#                    BESIDE run_report.R — not in your cwd, because this script
#                    setwd()s to its own folder to source census_report.R.
#                    Callers that want it elsewhere must pass an absolute path.
#
# Comparison regions are always Winnipeg CMA + Manitoba. For any other
# combination, edit the list above and source the file — that is what it is for.

.parse_args <- function(argv) {
  out <- list(); i <- 1L
  while (i <= length(argv)) {
    a <- argv[[i]]
    if (!grepl("^--", a)) stop("Unexpected argument: ", a, call. = FALSE)
    k <- sub("^--", "", a)
    if (grepl("=", k, fixed = TRUE)) {                     # --key=value
      out[[sub("=.*$", "", k)]] <- sub("^[^=]*=", "", k); i <- i + 1L
    } else {                                               # --key value
      if (i == length(argv) || grepl("^--", argv[[i + 1L]]))
        stop("Missing value for --", k, call. = FALSE)
      out[[k]] <- argv[[i + 1L]]; i <- i + 2L
    }
  }
  out
}

# find_region matches NATIONALLY: "Springfield" returns 4612047 (MB, pop 16142)
# and 1305034 (NB, pop 1641). Manitoba ids begin 46. Never take the first row —
# a wrong-province match yields a report that looks entirely correct.
.resolve_mb_csd <- function(pattern) {
  hits <- NULL
  invisible(capture.output(hits <- find_region(pattern, level = "CSD")))
  if (is.null(hits) || nrow(hits) == 0L)
    stop("No CSD anywhere in Canada matches '", pattern, "'.", call. = FALSE)
  mb <- hits[startsWith(as.character(hits$id), "46"), , drop = FALSE]
  if (nrow(mb) == 0L)
    stop("No MANITOBA CSD matches '", pattern, "'. It matched elsewhere:\n",
         paste(sprintf("  %s  %s (pop %s)", hits$id, hits$name, hits$pop),
               collapse = "\n"), call. = FALSE)
  if (nrow(mb) > 1L)
    stop("'", pattern, "' matches ", nrow(mb),
         " Manitoba CSDs. Disambiguate with one of:\n",
         paste(sprintf("  --csd %s   # %s (pop %s)", mb$id, mb$name, mb$pop),
               collapse = "\n"), call. = FALSE)
  mb
}

.name_for_csd <- function(id) {
  regs <- list_census_regions("CA21", use_cache = TRUE, quiet = TRUE)
  hit <- regs[as.character(regs$region) == id & regs$level == "CSD", , drop = FALSE]
  if (nrow(hit) == 1L) as.character(hit$name[1]) else NA_character_
}

.cli <- .parse_args(commandArgs(trailingOnly = TRUE))

if (length(.cli)) {
  .unknown <- setdiff(names(.cli), c("city", "csd", "name", "out"))
  if (length(.unknown))
    stop("Unknown argument(s): --", paste(.unknown, collapse = ", --"), call. = FALSE)
  if (!is.null(.cli$city) && !is.null(.cli$csd))
    stop("Pass --city or --csd, not both.", call. = FALSE)
  if (is.null(.cli$city) && is.null(.cli$csd))
    stop("Need --city <name> or --csd <id>.", call. = FALSE)

  if (!is.null(.cli$csd)) {
    if (!grepl("^46[0-9]{5}$", .cli$csd))
      stop("--csd must be a 7-digit Manitoba CSD id beginning 46; got '",
           .cli$csd, "'", call. = FALSE)
    .id <- .cli$csd
    .nm <- .name_for_csd(.id)
    if (is.na(.nm)) stop("No CA21 CSD has id ", .id, ".", call. = FALSE)
  } else {
    .hit <- .resolve_mb_csd(.cli$city)
    .id <- as.character(.hit$id[1]); .nm <- as.character(.hit$name[1])
    message("Resolved '", .cli$city, "' -> CSD ", .id, "  ", .nm)
  }
  if (!is.null(.cli$name)) .nm <- .cli$name

  # Subject FIRST — the first region drives the Trends sheet.
  regions <- list(list(CSD = .id),
                  `Winnipeg CMA` = list(CMA = "46602"),
                  `Manitoba`     = list(PR  = "46"))
  names(regions)[1] <- .nm

  output_file <- if (!is.null(.cli$out)) .cli$out else
    sprintf("Census_Report_%s_2021-%s.xlsx",
            gsub("[^A-Za-z0-9]+", "_", .nm), format(Sys.Date(), "%Y%m"))

  if (!dir.exists(dirname(output_file)))
    stop("Output folder does not exist: ", dirname(output_file), call. = FALSE)
}

# ---- Run ------------------------------------------------------------------

generate_report(regions, output_file)

# ---- One-time troubleshooting helpers -------------------------------------
#
# If generate_report() errors with "No vector found" or "Ambiguous",
# run these to see what cancensus actually publishes:
#
#   verify_vectors("CA21", DEMO_FIELDS)
#   verify_vectors("CA06", TRENDS_FIELDS)
#   verify_vectors("CA11", TRENDS_FIELDS)
#   verify_vectors("CA16", TRENDS_FIELDS)
#   verify_vectors("CA21", TRENDS_FIELDS)
#
# Then adjust the regex in TRENDS_FIELDS / DEMO_FIELDS inside census_report.R
# to match the published label for that census year.
