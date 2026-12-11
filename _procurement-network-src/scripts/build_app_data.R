#!/usr/bin/env Rscript
# =============================================================================
# build_app_data.R
#
# Builds the two small data files that the shinylive app ships, straight from
# the raw GuateCompras OCDS tables (data/raw/csv/YEAR/*.csv). It replaces the
# old two-step chain build_tender_bidder.R -> prep_network_data.R, so the monthly
# job does not need the 3 GB tender_bidder.csv, and it removes the duplicate
# bid rows (a firm listed twice in one bid, once with a missing id).
#
#   shiny/procurement-network/data/network.rds   buyer -> contractor edges
#   shiny/procurement-network/data/map.rds       municipality x year x modality
#
# Tables read per year: main, bids_details, bids_details_tenderers, awards,
# awards_suppliers, parties (only the columns that are needed).
#
# Definitions (same as the original app unless noted):
#   * Contractor = a bidder with an ACTIVE award in the tender (awards +
#     awards_suppliers). The edge value is the amount awarded to that supplier
#     (the old app used the bid amount; awards are the more accurate figure).
#   * Purchase date = date of the winning bid. Drives the year slider and the
#     presidential period of the network tab.
#   * single_bidder = exactly ONE distinct firm submitted a bid in the tender.
#   * Buyer type: Ministerios ("Ministerio de ..."), Municipalidades, Otras.
#   * Presidential period: Giammattei 2020-01-15..2024-01-14,
#                          Arevalo    2024-01-15..2028-01-14.
#   * MAP tab: one row per tender, grouped by the municipality of the buyer
#     (the municipalidad that bought, NOT where the project is), the YEAR THE
#     TENDER WAS PUBLISHED (tender_datePublished; it exists for every tender)
#     and the procurement method. Municipality = official code carried by the
#     buyer's GT-CISP identifier (1210 + department + municipality), matched to
#     the OCHA/CONRED boundaries as pcode "GT" + 4 digits.
#
# Usage:  Rscript scripts/build_app_data.R [raw_csv_dir]
#         (default raw_csv_dir = data/raw/csv; years are found automatically)
# =============================================================================

suppressPackageStartupMessages(library(data.table))

args <- commandArgs(trailingOnly = TRUE)
proj_dir <- normalizePath(file.path(dirname(sub("--file=", "",
              grep("--file=", commandArgs(FALSE), value = TRUE)[1])), ".."))
if (is.na(proj_dir) || !dir.exists(proj_dir)) proj_dir <- getwd()
raw_dir <- if (length(args) >= 1) args[1] else file.path(proj_dir, "data", "raw", "csv")
out_dir <- file.path(proj_dir, "shiny", "procurement-network", "data")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

years <- sort(as.integer(list.dirs(raw_dir, full.names = FALSE, recursive = FALSE)))
years <- years[!is.na(years) & file.exists(file.path(raw_dir, years, "main.csv"))]
stopifnot(length(years) > 0)
message("Years found in ", raw_dir, ": ", paste(years, collapse = ", "))

rd <- function(y, tbl, cols)
  fread(file.path(raw_dir, y, paste0(tbl, ".csv")), select = cols,
        colClasses = "character", showProgress = FALSE, na.strings = c("", "NA"))

# The registry's yearly files start in 2020, but they also hold ~15,000 records of
# tenders published in 2015-2019 (older tenders that were updated or finished in
# 2020 or later; most of them sit in the 2020 file). They are KEPT, but they are an
# INCOMPLETE, selected subset (2019 has ~7% of a normal year, 2015-2018 almost
# nothing), so the app flags every year before COMPLETE_FROM as incomplete.
COMPLETE_FROM <- 2020L

# --- helpers ----------------------------------------------------------------
buyer_type <- function(name) {
  fifelse(grepl("^\\s*ministerio de ", name, ignore.case = TRUE), "Ministerios",
  fifelse(grepl("municipalidad", name, ignore.case = TRUE), "Municipalidades",
          "Otras entidades"))
}
status_group <- function(s) {
  fifelse(is.na(s), "Otros",
  fifelse(s %in% c("Adjudicado", "Desierto", "No adjudicado", "Prescindido",
                   "Suspendido"), s, "Otros"))
}

# --- one pass per year -------------------------------------------------------
wins_l <- list(); tend_l <- list(); names_l <- list(); legal_l <- list()
muni_l <- list()

for (y in years) {
  message("Year ", y, " ...")

  main <- rd(y, "main", c("id", "buyer_id", "buyer_name", "tender_procurementMethodDetails",
                          "tender_statusDetails", "tender_datePublished"))
  setnames(main, c("main_id", "buyer_id", "buyer_name", "method", "status", "published"))

  bids <- rd(y, "bids_details", c("id", "main_id", "date"))
  setnames(bids, c("bid_id", "main_id", "bid_date"))
  bt <- rd(y, "bids_details_tenderers", c("bids_details_id", "id"))
  setnames(bt, c("bid_id", "bidder_id"))
  # A bid whose firm is listed twice (once with a missing id) keeps only the row
  # with the id.
  bt[, has_id := any(!is.na(bidder_id)), by = bid_id]
  bt <- bt[!(is.na(bidder_id) & has_id)][, has_id := NULL]
  bids <- merge(bids, bt, by = "bid_id", all.x = TRUE)

  # Distinct firms that bid in each tender -> single-bidder flag
  nb <- bids[!is.na(bidder_id), .(n_bidders = uniqueN(bidder_id)), by = main_id]
  main <- merge(main, nb, by = "main_id", all.x = TRUE)
  main[is.na(n_bidders), n_bidders := 0L]

  # Active awards, and the supplier(s) that received them
  aw <- rd(y, "awards", c("id", "main_id", "status", "value_amount", "value_currency"))
  aw <- aw[status == "active"]
  asu <- rd(y, "awards_suppliers", c("id", "awards_id", "main_id"))
  setnames(asu, "id", "bidder_id")
  win <- merge(aw[, .(awards_id = id, main_id, amount = as.numeric(value_amount))],
               asu, by = c("main_id", "awards_id"))
  win <- win[, .(amount = sum(amount, na.rm = TRUE)), by = .(main_id, bidder_id)]
  # Date of the winning bid (a firm can bid twice in one tender: take the first)
  bdate <- bids[!is.na(bidder_id), .(bid_date = min(bid_date, na.rm = TRUE)),
                by = .(main_id, bidder_id)]
  nwin_all <- nrow(win)
  win <- merge(win, bdate, by = c("main_id", "bidder_id"))        # winners that also bid
  if (nrow(win) < nwin_all)
    message("   ", nwin_all - nrow(win), " awarded suppliers without a bid row (dropped)")
  win <- merge(win, main[, .(main_id, buyer_id, buyer_name, n_bidders)], by = "main_id")
  wins_l[[as.character(y)]] <- win

  tend_l[[as.character(y)]] <- main[, .(main_id, buyer_name, method, status, published, n_bidders)]

  # Parties: contractor names/legal type and the municipality code of each buyer
  pa <- rd(y, "parties", c("id", "name", "roles", "identifier_scheme", "identifier_id",
                           "details_legalEntityTypeDetail_description"))
  ctr <- pa[grepl("tenderer|supplier", roles)]
  names_l[[as.character(y)]] <- ctr[, .(bidder_id = id, name)]
  legal_l[[as.character(y)]] <- ctr[!is.na(details_legalEntityTypeDetail_description),
                                    .(bidder_id = id, legal = details_legalEntityTypeDetail_description)]
  muni_l[[as.character(y)]] <- pa[grepl("buyer", roles) & identifier_scheme == "GT-CISP" &
                                    grepl("^1210\\d{4}$", identifier_id) &
                                    grepl("^\\s*municipalidad", name, ignore.case = TRUE),
                                  .(buyer_name = name, pcode = paste0("GT", substr(identifier_id, 5, 8)))]
  rm(main, bids, bt, nb, aw, asu, win, bdate, pa, ctr); invisible(gc())
}

wins  <- rbindlist(wins_l);  tend <- rbindlist(tend_l)
stopifnot(!anyDuplicated(tend$main_id))

# =============================================================================
# 1. NETWORK DATA
# =============================================================================
wins[, bid_day := as.Date(substr(bid_date, 1, 10))]
wins[, purchase_year := year(bid_day)]
message("Awards dated before ", COMPLETE_FROM, " (kept, flagged as incomplete): ",
        format(wins[purchase_year < COMPLETE_FROM, .N], big.mark = ","))
gia <- wins$bid_day >= as.Date("2020-01-15") & wins$bid_day <= as.Date("2024-01-14")
are <- wins$bid_day >= as.Date("2024-01-15") & wins$bid_day <= as.Date("2028-01-14")
wins[, presidential_period := fifelse(gia, "Giammattei", fifelse(are, "Arevalo", NA_character_))]
wins[, buyer_type := buyer_type(buyer_name)]
wins[, single_bidder := n_bidders == 1L]
message("Awarded buyer-contractor-tender rows: ", format(nrow(wins), big.mark = ","),
        " (single-bidder: ", format(wins[single_bidder == TRUE, .N], big.mark = ","), ")")

canon <- function(id, name) {   # one name per id: its most frequent spelling
  d <- data.table(id = id, name = name)[!is.na(name) & name != ""]
  unique(d[, .N, by = .(id, name)][order(id, -N)], by = "id")[, .(id, name)]
}
buyer_names      <- canon(wins$buyer_id, wins$buyer_name)
contractor_names <- canon(rbindlist(names_l)$bidder_id, rbindlist(names_l)$name)
contractor_names <- contractor_names[id %in% wins$bidder_id]
legal <- rbindlist(legal_l)[, .N, by = .(bidder_id, legal)]
legal <- unique(legal[order(bidder_id, -N)], by = "bidder_id")[, .(contractor_id = bidder_id, legal_type = legal)]

edges <- wins[, .(n_awards = .N, value_gtq = sum(amount, na.rm = TRUE)),
              by = .(buyer_id, contractor_id = bidder_id, buyer_type,
                     purchase_year, presidential_period, single_bidder)]

buyers <- unique(wins[, .(buyer_id, buyer_type)])
buyers <- buyer_names[buyers, on = c(id = "buyer_id")]
setnames(buyers, c("id", "name"), c("buyer_id", "buyer_name")); setorder(buyers, buyer_name)

contractors <- copy(contractor_names)
setnames(contractors, c("id", "name"), c("contractor_id", "contractor_name"))
contractors[legal, legal_type := i.legal_type, on = "contractor_id"]
contractors[is.na(legal_type), legal_type := "No disponible"]
setorder(contractors, contractor_name)

# First and last purchase date, shown in the app text (derived, not hardcoded)
date_range <- range(wins$bid_day, na.rm = TRUE)

net <- list(
  edges = edges, buyers = buyers, contractors = contractors,
  years = sort(unique(edges$purchase_year)),
  buyer_types = c("Ministerios", "Municipalidades", "Otras entidades"),
  periods = c("Giammattei", "Arevalo"),
  date_range = date_range,
  complete_from = COMPLETE_FROM,
  built_at = as.character(Sys.time())
)
saveRDS(net, file.path(out_dir, "network.rds"), compress = "xz")
message("network.rds: ", nrow(edges), " edge rows, ", nrow(buyers), " buyers, ",
        nrow(contractors), " contractors, ", format(date_range[1]), " to ", format(date_range[2]))

# =============================================================================
# 2. MAP DATA (municipality x publication year x method)
# =============================================================================
muni <- unique(rbindlist(muni_l))
# One code per municipality name; the fideicomisos that share a municipality's
# code are excluded because only names starting with "MUNICIPALIDAD" are kept.
stopifnot(!anyDuplicated(muni$buyer_name))
message("Municipal buyers with a code: ", nrow(muni), " (", uniqueN(muni$pcode), " codes)")

tend[, pub_year := as.integer(substr(published, 1, 4))]
message("Tenders published before ", COMPLETE_FROM, " (kept, flagged as incomplete): ",
        format(tend[pub_year < COMPLETE_FROM, .N], big.mark = ","))
# Tenders whose buyer is a municipalidad by NAME (used to check that all of them get a code)
n_named <- tend[grepl("^\\s*municipalidad", buyer_name, ignore.case = TRUE), .N]
tend <- merge(tend, muni, by = "buyer_name")
n_mun_tenders <- tend[, .N]
message("Tenders by municipalities: ", format(n_mun_tenders, big.mark = ","))
tend[, status_group := status_group(status)]

# (a) counts by method x outcome
stats <- tend[, .(n = .N), by = .(pcode, year = pub_year, method, status_group)]
setorder(stats, pcode, year, method, status_group)

# (b) licitaciones + cotizaciones that were awarded: how many had ONE bidder
LC <- c("Licitación Pública (Art. 17 LCE)", "Cotización (Art. 38 LCE)")
single <- tend[method %in% LC & status == "Adjudicado",
               .(n_awarded = .N, n_single = sum(n_bidders == 1L)),
               by = .(pcode, year = pub_year)]
setorder(single, pcode, year)

mp <- list(stats = stats, single = single, methods_lc = LC,
           status_groups = c("Adjudicado", "Desierto", "No adjudicado", "Prescindido",
                             "Suspendido", "Otros"),
           years = sort(unique(stats$year)), built_at = as.character(Sys.time()))
saveRDS(mp, file.path(out_dir, "map.rds"), compress = "xz")
message("map.rds: ", nrow(stats), " stat rows, ", nrow(single), " single-bidder rows, ",
        uniqueN(stats$pcode), " municipalities")

# =============================================================================
# 3. SANITY CHECKS -- the monthly job must fail (and publish nothing) if the
#    download or the format changed in a way that would break the app.
# =============================================================================
stopifnot(
  "too few network edges"            = nrow(edges) > 100000,
  "too few municipalities"           = uniqueN(stats$pcode) >= 330,
  "every municipal tender needs a municipality code" = sum(stats$n) == n_named,
  "newest award is more than 6 months old" = as.numeric(Sys.Date() - date_range[2]) < 183,
  "missing years in the map data"    = all(years %in% mp$years),
  "implausible years (bad dates?)"   = min(edges$purchase_year) >= 2010 && min(mp$years) >= 2010 &&
                                       max(edges$purchase_year) <= as.integer(format(Sys.Date(), "%Y"))
)

# Short summary, used as the body of the monthly pull request
writeLines(c(
  sprintf("Data built on %s from %d yearly OCDS archives (%s-%s).",
          format(Sys.Date()), length(years), min(years), max(years)),
  "",
  sprintf("- Awards: %s buyer-contractor-tender records, %s to %s",
          format(nrow(wins), big.mark = ","), format(date_range[1]), format(date_range[2])),
  sprintf("- Network: %s buyers, %s contractors, %s edge rows",
          format(nrow(buyers), big.mark = ","), format(nrow(contractors), big.mark = ","),
          format(nrow(edges), big.mark = ",")),
  sprintf("- Map: %s municipal tenders in %d municipalities; %s awarded licitaciones and cotizaciones (%.1f%% with a single bidder)",
          format(sum(stats$n), big.mark = ","), uniqueN(stats$pcode),
          format(sum(single$n_awarded), big.mark = ","),
          100 * sum(single$n_single) / sum(single$n_awarded))
), file.path(proj_dir, "build_summary.md"))
message("Done.")
