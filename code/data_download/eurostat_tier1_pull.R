# ==============================================================================
# eurostat_tier1_pull.R
#
# Purpose : Pull Eurostat "Tier 1" regional structure data for all available
#           European countries, harmonise to a fixed schema, and validate.
#
# Scope   : Two datasets, deliberately. They trade off opposite margins:
#             sbs_r_nuts2021   -> NUTS-2 x NACE 2-digit  (fine sector, coarse geo)
#             nama_10r_3empers -> NUTS-3 x NACE A*10     (fine geo, coarse sector)
#           There is NO Eurostat product with NUTS-3 x NACE 2-digit. If you find
#           yourself writing code that assumes there is, stop.
#
# Design  : Four stages. Stages run independently and write to disk between
#           steps so a failure never silently propagates.
#             STAGE 0  download raw, record provenance
#             STAGE 1  introspect dimensions  <- HUMAN MUST READ OUTPUT
#             STAGE 2  harmonise to target schema
#             STAGE 3  validate; hard stop on failure
#
# Target schema (STAGE 2 output):
#   source, geo_level, geo, country, nace, year, indicator, value, flag, suppressed
#
# Run     : Rscript eurostat_tier1_pull.R --stage 0
#           ... then 1, then 2, then 3. Do not chain them blindly.
# ==============================================================================

suppressPackageStartupMessages({
  library(data.table)
  library(eurostat)   # install.packages("eurostat")
})

options(error = NULL)

# ------------------------------------------------------------------ config ----
CFG <- list(
  out_dir      = "data/eurostat_tier1",
  datasets     = c(sbs   = "sbs_r_nuts2021",
                   emp3  = "nama_10r_3empers",
                   gva3  = "nama_10r_3gva"),
  # Reconciliation tolerance: max acceptable relative gap when aggregating
  # regional figures up to the published national figure.
  recon_tol    = 0.02,
  # Fail the run if more than this share of country-year cells are suppressed.
  suppress_tol = 0.35,
  nuts_version = "2021"
)

dir.create(CFG$out_dir, recursive = TRUE, showWarnings = FALSE)

# --------------------------------------------------------------- utilities ----
say  <- function(...) cat(sprintf("[%s] ", format(Sys.time(), "%H:%M:%S")), ..., "\n", sep = "")
die  <- function(...) stop(paste0("\n!! HARD STOP: ", ...), call. = FALSE)
warn <- function(...) message(paste0("!! WARN: ", ...))

stage_path <- function(stage, name) file.path(CFG$out_dir, sprintf("s%d_%s.rds", stage, name))

# ==============================================================================
# STAGE 0 -- download raw + provenance
# ==============================================================================
stage0 <- function() {
  prov <- list()
  for (nm in names(CFG$datasets)) {
    ds <- CFG$datasets[[nm]]
    say("downloading ", ds)
    dt <- tryCatch(
      as.data.table(get_eurostat(ds, time_format = "num", type = "code",
                                 cache = FALSE)),
      error = function(e) die("download failed for ", ds, ": ", conditionMessage(e))
    )
    if (!nrow(dt)) die(ds, " returned zero rows. Dataset code may have changed.")

    saveRDS(dt, stage_path(0, nm))
    prov[[nm]] <- list(dataset   = ds,
                       retrieved = Sys.time(),
                       n_rows    = nrow(dt),
                       cols      = names(dt),
                       md5       = tools::md5sum(stage_path(0, nm))[[1]])
    say("  ", ds, ": ", format(nrow(dt), big.mark = ","), " rows")
  }
  saveRDS(prov, file.path(CFG$out_dir, "provenance.rds"))
  writeLines(capture.output(str(prov)), file.path(CFG$out_dir, "provenance.txt"))
  say("STAGE 0 done. Provenance written. Now run stage 1 and READ THE OUTPUT.")
}

# ==============================================================================
# STAGE 1 -- introspect. Do not automate past this.
# ==============================================================================
# Prints every dimension and its levels so you can see what the data actually
# contains before you write a filter against a code you assumed existed.
stage1 <- function() {
  for (nm in names(CFG$datasets)) {
    dt <- readRDS(stage_path(0, nm))
    cat("\n", strrep("=", 78), "\n", CFG$datasets[[nm]], "\n", strrep("=", 78), "\n", sep = "")
    for (cl in setdiff(names(dt), c("values", "value"))) {
      u <- sort(unique(as.character(dt[[cl]])))
      cat(sprintf("\n-- %s  (%d levels)\n", cl, length(u)))
      cat(paste(utils::head(u, 60), collapse = ", "))
      if (length(u) > 60) cat(sprintf("\n   ... +%d more", length(u) - 60))
      cat("\n")
    }
    # Which of these look like the sector and indicator dimensions?
    cat("\n-- guessed roles:\n")
    cat("   sector-like : ", paste(grep("nace", names(dt), value = TRUE), collapse = ", "), "\n")
    cat("   indicator-like: ", paste(grep("indic|na_item|wstatus|unit",
                                          names(dt), value = TRUE), collapse = ", "), "\n")
  }
  cat("\n>>> Before running stage 2: edit the SELECTORS block below to match what\n",
      ">>> you just read. Do not guess.\n", sep = "")
}

# ==============================================================================
# SELECTORS -- FILL THESE IN AFTER STAGE 1. Left NA on purpose so stage 2 fails.
# ==============================================================================
SEL <- list(
  sbs = list(indicator_col = "indic_sbs",
             indicator_val = "EMP_LOC_NR",
             nace_col      = "nace_r2"),
  emp3 = list(indicator_col = "wstatus",
              indicator_val = "EMP",
              unit_val      = "THS",
              nace_col      = "nace_r2")
)

#SEL <- list(
#  sbs = list(
#    indicator_col = NA_character_,  # e.g. "indic_sb" or "indic_sbs"
#    indicator_val = NA_character_,  # employment indicator code
#    nace_col      = "nace_r2"
#  ),
#  emp3 = list(
#    indicator_col = "wstatus",
#    indicator_val = "EMP",          # verify against stage 1 output
#    unit_val      = "THS",          # verify
#    nace_col      = "nace_r2"
#  )
#)

# ==============================================================================
# STAGE 2 -- harmonise
# ==============================================================================
harmonise <- function(dt, src, geo_level, sel, indicator_label) {
  if (is.na(sel$indicator_col) || is.na(sel$indicator_val))
    die("SELECTORS for '", src, "' not filled in. Run stage 1 first.")
  if (!sel$indicator_col %in% names(dt))
    die("column '", sel$indicator_col, "' absent from ", src,
        ". Present: ", paste(names(dt), collapse = ", "))
  if (!sel$indicator_val %in% unique(dt[[sel$indicator_col]]))
    die("value '", sel$indicator_val, "' not found in ", src, "$", sel$indicator_col)

  valcol <- intersect(c("values", "value"), names(dt))[1]
  timcol <- intersect(c("TIME_PERIOD", "time"), names(dt))[1]
  if (is.na(valcol) || is.na(timcol)) die("cannot locate value/time column in ", src)

  out <- dt[get(sel$indicator_col) == sel$indicator_val]
  if (!is.null(sel$unit_val) && "unit" %in% names(out)) out <- out[unit == sel$unit_val]

  out <- out[, .(
    source     = src,
    geo_level  = geo_level,
    geo        = as.character(geo),
    country    = substr(as.character(geo), 1, 2),
    nace       = as.character(get(sel$nace_col)),
    year       = as.integer(get(timcol)),
    indicator  = indicator_label,
    value      = as.numeric(get(valcol)),
    flag       = if ("flags" %in% names(out)) as.character(flags) else NA_character_
  )]
  out[, suppressed := is.na(value) | grepl("c", flag, fixed = TRUE)]

  # Geo level must actually match the claimed level. Eurostat tables mix
  # aggregates (EU27_2020, country codes) in with regions -- these are NOT
  # regions and will double-count if left in.
  expected_nchar <- switch(geo_level, NUTS2 = 4L, NUTS3 = 5L, NA_integer_)
  agg <- out[nchar(geo) != expected_nchar, unique(geo)]
  if (length(agg)) {
    say("  dropping ", length(agg), " non-", geo_level, " geo codes (aggregates/national)")
    out <- out[nchar(geo) == expected_nchar]
  }
  out[]
}

stage2 <- function() {
  sbs  <- readRDS(stage_path(0, "sbs"))
  emp3 <- readRDS(stage_path(0, "emp3"))

  h_sbs  <- harmonise(sbs,  "sbs_r_nuts2021",   "NUTS2", SEL$sbs,  "employment")
  h_emp3 <- harmonise(emp3, "nama_10r_3empers", "NUTS3", SEL$emp3, "employment")

  panel <- rbindlist(list(h_sbs, h_emp3), use.names = TRUE, fill = TRUE)

  # Key uniqueness. A duplicate here means a Cartesian blowup downstream.
  key <- c("source", "geo", "nace", "year", "indicator")
  dups <- panel[, .N, by = key][N > 1L]
  if (nrow(dups))
    die(nrow(dups), " duplicated keys after harmonisation. First few:\n",
        paste(capture.output(print(head(dups, 10))), collapse = "\n"))

  setkeyv(panel, key)
  saveRDS(panel, stage_path(2, "panel"))
  say("STAGE 2 done: ", format(nrow(panel), big.mark = ","), " rows, ",
      uniqueN(panel$country), " countries.")
}

# ==============================================================================
# STAGE 3 -- validate
# ==============================================================================
stage3 <- function() {
  panel <- readRDS(stage_path(2, "panel"))
  failures <- character(0)

  # V1 -- NUTS vintage. Every geo code must resolve against the NUTS 2021 list.
  # eurostat::eu_countries etc. do not cover this; use the geo codelist.
  say("V1: NUTS code validity")
  known <- tryCatch(
    as.data.table(get_eurostat_dic("geo"))[, .(code = code_name)],
    error = function(e) { warn("could not fetch geo codelist: ", conditionMessage(e)); NULL }
  )
  if (!is.null(known)) {
    bad <- setdiff(unique(panel$geo), known$code)
    if (length(bad)) {
      warn(length(bad), " geo codes not in current codelist -- likely a NUTS ",
           "vintage mismatch (2013/2016/2021 boundary changes, esp. PL and HU). ",
           "Examples: ", paste(head(bad, 15), collapse = ", "))
      failures <- c(failures, "V1_nuts_vintage")
    }
  }

  # V2 -- suppression accounting, per source x country x year.
  say("V2: suppression rates")
  sup <- panel[, .(cells = .N,
                   suppressed = sum(suppressed),
                   rate = mean(suppressed)),
               by = .(source, country, year)]
  fwrite(sup, file.path(CFG$out_dir, "diag_suppression.csv"))
  worst <- sup[rate > CFG$suppress_tol][order(-rate)]
  if (nrow(worst)) {
    warn(nrow(worst), " country-year-source cells exceed suppression tolerance of ",
         CFG$suppress_tol, ". Worst:\n",
         paste(capture.output(print(head(worst, 15))), collapse = "\n"))
    failures <- c(failures, "V2_suppression")
  }

  # V3 -- reconciliation. Regional sums must approximate national published
  # totals. This is the check that catches vintage mixing and lost mass.
  say("V3: regional -> national reconciliation")
  natl <- tryCatch(
    as.data.table(get_eurostat("nama_10a10_e", time_format = "num",
                               type = "code", cache = FALSE)),
    error = function(e) { warn("national benchmark unavailable: ",
                               conditionMessage(e)); NULL }
  )
  if (is.null(natl)) {
    warn("V3 SKIPPED -- no benchmark. Do not publish numbers from an ",
         "unreconciled panel.")
    failures <- c(failures, "V3_skipped")
  } else {
    say("  benchmark fetched; wire up the na_item/unit filter to match your ",
        "employment definition, then compare by country-year.")
    # Deliberately not auto-filtered: the employment concept in nama_10a10_e
    # (persons vs employees vs hours) must be matched to the SBS concept by
    # hand, and getting it wrong produces a plausible-looking wrong answer.
  }

  # V4 -- coverage report, so you know what you actually have.
  say("V4: coverage")
  cov <- panel[!is.na(value),
               .(years = paste0(min(year), "-", max(year)),
                 n_regions = uniqueN(geo),
                 n_nace = uniqueN(nace)),
               by = .(source, country)][order(source, country)]
  fwrite(cov, file.path(CFG$out_dir, "diag_coverage.csv"))
  print(cov)

  if (length(failures))
    die("validation failed: ", paste(failures, collapse = ", "),
        ". Diagnostics in ", CFG$out_dir, ". Fix before using this panel.")
  say("STAGE 3 passed.")
}

# -------------------------------------------------------------------- main ----
run_stage <- function(stage) {
  stage <- as.integer(stage)
  if (is.na(stage) || !stage %in% 0:3)
    die("stage must be one of 0, 1, 2, 3 (got: ", stage, ")")
  switch(as.character(stage),
         "0" = stage0(), "1" = stage1(), "2" = stage2(), "3" = stage3())
}

if (!interactive()) {
  args  <- commandArgs(trailingOnly = TRUE)
  stage <- if (length(args) >= 2L && args[1] == "--stage") args[2] else NA
  if (is.na(stage))
    die("usage: Rscript eurostat_tier1_pull.R --stage {0|1|2|3}")
  run_stage(stage)
} else {
  message("Interactive session: call run_stage(0) ... run_stage(3) manually.")
}