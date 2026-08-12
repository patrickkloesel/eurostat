# ==============================================================================
# eurostat_tier1_splice.R
#
# Purpose : Extend the Tier 1 regional SBS panel back before 2021 by splicing
#           the legacy regional table onto sbs_r_nuts2021.
#
# THE CENTRAL PROBLEM
#   Legacy regional SBS ends 2020. sbs_r_nuts2021 starts 2021. There is NO
#   overlap year, so the level shift caused by the EBS Regulation (2019/2152)
#   methodology change cannot be estimated from the SBS data itself -- and it
#   coincides exactly with the COVID rebound.
#
#   This script therefore does NOT produce a single continuous series. It
#   produces a panel with an explicit `regime` column (PRE_EBS / POST_EBS) plus
#   diagnostics that quantify how big the break is, using the regional accounts
#   (nama_10r_*, continuous 2000-2024) as an external benchmark.
#
#   Whether you then adjust, control for the regime, or restrict to within-
#   regime variation is a modelling decision. It is deliberately NOT made here.
#
# Variable concordance (Eurostat EBS correspondence table, sbs_esms_an_1.pdf):
#   EMP_LOC_NR      <-> V16110   persons employed in local units
#   WAGE_LOC_MEUR   <-> V13320   wages and salaries in local units
#   LOC_NR          <-> V11210   local units
#   (EMP_PLOC_NR, LC_EMP_LOC_TEUR, *_PC are DERIVED -- no historical code.
#    Compute them from the three above if you need them pre-2021.)
#
# Run order: eurostat_tier1_pull.R stages 0-1 first, then this.
# ==============================================================================

suppressPackageStartupMessages({library(data.table); library(eurostat)})

source("code/data_download/eurostat_tier1_pull.R", local = FALSE)   # reuses CFG, say(), die(), etc.

LEGACY <- list(
  dataset = "sbs_r_nuts06_r2",   # VERIFY via introspection before trusting
  concord = c(EMP_LOC_NR    = "V16110",
              WAGE_LOC_MEUR = "V13320",
              LOC_NR        = "V11210")
)

# ------------------------------------------------------------------------------
# S0b -- download legacy, then INTROSPECT. Do not skip the introspection.
# ------------------------------------------------------------------------------
splice_download <- function() {
  say("downloading ", LEGACY$dataset)
  dt <- tryCatch(
    as.data.table(get_eurostat(LEGACY$dataset, time_format = "num",
                               type = "code", cache = FALSE)),
    error = function(e)
      die("legacy download failed: ", conditionMessage(e),
          "\n  The dataset code may differ. Search the Eurostat databrowser for ",
          "regional SBS pre-2021 and update LEGACY$dataset.")
  )
  saveRDS(dt, stage_path(0, "sbs_legacy"))
  say("  ", nrow(dt), " rows")

  cat("\n", strrep("=", 78), "\n", LEGACY$dataset, "\n", strrep("=", 78), "\n", sep = "")
  for (cl in setdiff(names(dt), c("values", "value"))) {
    u <- sort(unique(as.character(dt[[cl]])))
    cat(sprintf("\n-- %s (%d levels)\n%s\n", cl, length(u),
                paste(utils::head(u, 60), collapse = ", ")))
  }
  cat("\n>>> CHECK: (a) which column holds V16110-style codes;",
      "\n>>>        (b) year range; (c) whether geo codes look like NUTS 2013",
      "\n>>>            (PL11/PL12/PL31 present) or NUTS 2016+ (PL71/PL91 present).\n")
}

# ------------------------------------------------------------------------------
# S2b -- harmonise legacy to the same schema, tag regime
# ------------------------------------------------------------------------------
splice_harmonise <- function(indicator_col = "indic_sb",
                             target        = "EMP_LOC_NR") {
  leg <- readRDS(stage_path(0, "sbs_legacy"))
  hist_code <- LEGACY$concord[[target]]
  if (is.null(hist_code)) die(target, " has no historical counterpart. It is a ",
                              "derived indicator -- compute it from levels.")
  if (!indicator_col %in% names(leg))
    die("column '", indicator_col, "' absent. Present: ",
        paste(names(leg), collapse = ", "))
  if (!hist_code %in% unique(leg[[indicator_col]]))
    die("historical code ", hist_code, " not present in ", LEGACY$dataset)

  valcol <- intersect(c("values", "value"), names(leg))[1]
  timcol <- intersect(c("TIME_PERIOD", "time"), names(leg))[1]

  out <- leg[get(indicator_col) == hist_code][, .(
    source    = LEGACY$dataset,
    regime    = "PRE_EBS",
    geo_level = "NUTS2",
    geo       = as.character(geo),
    country   = substr(as.character(geo), 1, 2),
    nace      = as.character(nace_r2),
    year      = as.integer(get(timcol)),
    indicator = target,
    value     = as.numeric(get(valcol)),
    flag      = if ("flags" %in% names(leg)) as.character(flags) else NA_character_
  )]
  # NUTS2 only; drop aggregates AND extra-regio (ATZZ etc. are 4 chars too)
  out <- out[nchar(geo) == 4L & !grepl("^[A-Z]{2}Z+$", geo)]
  out[, suppressed := is.na(value) | grepl("c", flag, fixed = TRUE)]

  modern <- readRDS(stage_path(2, "panel"))[source == "sbs_r_nuts2021" &
                                            indicator == "employment"]
  modern[, `:=`(regime = "POST_EBS", indicator = target)]

  # --- overlap check: this SHOULD be empty. If it isn't, that's a gift.
  ov <- intersect(unique(out$year), unique(modern$year))
  if (length(ov))
    say("!! OVERLAP YEARS FOUND: ", paste(ov, collapse = ", "),
        " -- use these to estimate the break directly.")
  else
    warn("No overlap years (expected). Break magnitude is not identified from ",
         "SBS alone. Run splice_break_diag().")

  panel <- rbindlist(list(out, modern), use.names = TRUE, fill = TRUE)

  # --- coverage intersection: NACE and geo sets differ across the regimes.
  nace_both <- intersect(out[!is.na(value), unique(nace)],
                         modern[!is.na(value), unique(nace)])
  geo_both  <- intersect(out[!is.na(value), unique(geo)],
                         modern[!is.na(value), unique(geo)])
  say("NACE codes in both regimes: ", length(nace_both),
      " (pre: ", uniqueN(out$nace), ", post: ", uniqueN(modern$nace), ")")
  say("NUTS2 codes in both regimes: ", length(geo_both),
      " -- codes present in only one regime indicate a NUTS vintage change")
  vint <- setdiff(union(out$geo, modern$geo), geo_both)
  if (length(vint))
    fwrite(data.table(geo = sort(vint)),
           file.path(CFG$out_dir, "diag_geo_regime_mismatch.csv"))

  panel[, balanced := nace %in% nace_both & geo %in% geo_both]
  dups <- panel[, .N, by = .(source, geo, nace, year, indicator)][N > 1L]
  if (nrow(dups)) die(nrow(dups), " duplicated keys after splice.")

  saveRDS(panel, stage_path(2, "panel_spliced"))
  say("spliced panel: ", format(nrow(panel), big.mark = ","), " rows, years ",
      min(panel$year), "-", max(panel$year))
}

# ------------------------------------------------------------------------------
# S3b -- break diagnostic against a CONTINUOUS external benchmark
# ------------------------------------------------------------------------------
# Logic: real economic change moves both SBS and the regional accounts. A
# definitional change moves only SBS. So a jump in the ratio at 2021 measures
# the break. Benchmark = nama_10r_2emhrw / nama_10r_3empers aggregated to NUTS2.
splice_break_diag <- function() {
  panel <- readRDS(stage_path(2, "panel_spliced"))

  bench <- as.data.table(get_eurostat("nama_10r_2emhrw", time_format = "num",
                                      type = "code", cache = FALSE))
  # NOTE: verify wstatus/unit/nace codings by introspection before trusting.
  say("benchmark dims: ", paste(names(bench), collapse = ", "))

  sbs_tot <- panel[nace == "TOTAL" | nace %in% c("B-N", "B-S"),
                   .(sbs = sum(value, na.rm = TRUE)), by = .(geo, year, regime)]
  if (!nrow(sbs_tot))
    die("no usable SBS total aggregate found. Inspect unique(panel$nace) and ",
        "pick a consistent economy-wide code present in BOTH regimes.")

  say("Next: join sbs_tot to the benchmark on geo-year, compute ratio = sbs/bench,")
  say("then for each country regress ratio on year with a 2021 step dummy.")
  say("A significant, similarly-signed step across most countries = definitional")
  say("break. Heterogeneous or absent step = mostly real change.")
  say("Report the estimated step in the paper's data appendix either way.")

  fwrite(sbs_tot, file.path(CFG$out_dir, "diag_sbs_totals_for_break.csv"))
}
