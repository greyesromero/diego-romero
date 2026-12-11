# Guatecompras Data Project — Shiny (shinylive) app

Interactive app on GuateCompras data. It runs entirely in the visitor's browser
via **shinylive** (WebAssembly) — no R server required — so it is a folder of
static files on diego-romero.com (`/procurement-network/`).

## Files
```
shiny/procurement-network/
├── app.R                  # the Shiny app (two tabs)
├── data/network.rds       # buyer -> contractor edges          (rebuilt monthly)
├── data/map.rds           # municipality x year x modality     (rebuilt monthly)
├── data/municipios.rds    # municipal boundaries (OCHA/CONRED 2019); static
└── README.md              # this file
scripts/build_app_data.R        # raw OCDS tables -> network.rds + map.rds
scripts/prep_map_geometry.R     # one-off: shapefile -> municipios.rds
scripts/fetch_tables.sh         # download the yearly archives, keep 6 tables
scripts/inject_beacon.py        # re-add the Cloudflare analytics beacon after export
scripts/update_app.sh           # run the whole refresh by hand, locally
scripts/sync_to_site_repo.sh    # copy app + pipeline into the website repo
shiny/_site/                    # exported static site (what is hosted)
```

## The two tabs

**Red compradores–contratistas** (the original app). Bipartite network of buyers and
the contractors that got awards from them; *Tipo de red* (all contracts vs. only
single-bidder contracts), buyer-type / specific-buyer filters, presidential
period, contractor view, year slider, "strongest links" slider.

**Mapa municipal** (new).
- Each municipality is coloured by the **share of awarded licitaciones and
  cotizaciones that had a single bidder** (one firm submitted a bid). Fixed bins
  (0–50, 50–70, 70–80, 80–90, 90–95, 95–100 %), so colours mean the same in every
  year selection. Grey = no awarded licitaciones/cotizaciones in the period.
- **Year selector:** a two-handle slider. Put both handles on one year for a single
  year, or spread them for a range.
- **Click a municipality** to see a table of its procedures, one row per
  modality and one column per outcome: *Adjudicados*, *Desiertos*, *No
  adjudicados*, *Prescindidos*, *Suspendidos* and *Otros* (still open: vigente /
  evaluación), plus totals and the single-bidder line.
- Bilingual like the rest of the app.

- **Histogram under the map:** number of municipalities in each of the 7 bars = the 6
  colour bins plus a grey "Sin datos / No data" bar (municipalities with no awarded
  licitaciones or cotizaciones in the selected years). It follows the year selector
  and always adds up to 340.

### Tabs
Three browser-style tabs (CSS in `app.R`): **Buyer–contractor network**, **Municipal
Procurement** (map, histogram, table) and **Definitions**. The Definitions tab holds the
single-bidder definition and one entry per procurement modality, in `MODALITIES` /
`MODALITIES_OTHER` in `app.R` (Spanish + English). Texts paraphrase the Ley de
Contrataciones del Estado (Decreto 57-92, text with reforms through Decreto 9-2015, from
the Contraloría PDF) and cite articles; **re-check the amounts (Q10,000 / Q90,000 / Q900,000)
if the law is reformed** (a replacement bill was pending in Congress in late 2026).
The modality names are GuateCompras' own labels from the open data.

### Footer
Every page ends with a bilingual "Fuente de los datos / Data source" note (GuateCompras
OCDS data via the Open Contracting Partnership registry, OCHA/CONRED boundaries, monthly
refresh, last-updated date and period, "not official" disclaimer, author). Its text is
`footer_ui()` in `app.R`; the dates come from the data, so they update on every refresh.

### Name
The app is called **Guatecompras Data Project** in three places: the website menu
(`_data/navigation.yml` in the website repo), the header inside the app, and the browser
tab title (set after each export by `scripts/inject_beacon.py`, which also re-adds the
analytics beacon). The page address stays `/procurement-network/` so old links work.

### Definitions used by the map
- **Municipality = the buying municipalidad**, not where the project is built.
  Only purchases by municipalidades appear (340 municipalities).
- **Linking a buyer to a municipality:** the buyer's `GT-CISP` identifier is
  `1210` + department + municipality (Jutiapa = 12102201); it is matched to the
  boundaries' `ADM2_PCODE` as `GT2201`. Two *fideicomisos* share the codes of
  Guatemala City and Villa Nueva; they are excluded because only names starting with
  "MUNICIPALIDAD" are kept.
- **Year = year the tender was published** (`tender_datePublished`, present for
  every tender). The network tab instead uses the winning-bid date.
- **Single bidder** = exactly one distinct firm submitted a bid in the tender.
  The share is computed over *awarded* licitaciones + cotizaciones.
- **"Cancelado":** GuateCompras has almost no "cancelled" status (4 tenders in total).
  The closest is *Prescindido* (the buyer dropped the procedure), shown separately
  with *Desierto*, *No adjudicado* and *Suspendido*.
- No basemap tiles: tile services change their terms (CartoDB now needs a key),
  and the outlines are enough.

> **Read the map with care.** Among municipalities the single-bidder share is very
> high (about 82 % of awarded licitaciones/cotizaciones in 2020, 94 % from 2023 on),
> against roughly 45–55 % for other buyers. The bins are fine at the top end for
> that reason. A single bid can reflect little competition, but also how bids are
> recorded in GuateCompras.

## Years before 2020 (incomplete)
GuateCompras' open data start in 2020, but the yearly files also hold about 15,000
tenders published in **2015–2019**: older tenders that were updated or finished in 2020
or later (most sit in the 2020 file). The app **keeps them and the year sliders reach
back to 2015**, but they are an incomplete, selected subset: 2019 has roughly 7 % of a
normal year, 2015–2018 almost nothing, and most are direct purchases. So:
- both sliders **open on 2020–latest**, and
- a **warning appears** whenever the selected years include anything before 2020.
- The cut-off is `COMPLETE_FROM` in `scripts/build_app_data.R` (stored in `network.rds`).
- Presidential periods (network tab) only cover 2020-01-15 onward, so earlier awards have none.

## Data (built by `scripts/build_app_data.R`)
Reads six raw OCDS tables per year (`main`, `bids_details`,
`bids_details_tenderers`, `awards`, `awards_suppliers`, `parties`). Duplicate bid
rows (a firm listed twice in one bid, once with a missing id) are removed.

- **Value shown in the network tab = amount awarded to the supplier** (active
  awards). The previous version summed the winning bids' *amounts*, which overstates
  the value when a firm bids on several lots and wins only some (about 4 % of
  winning bids in 2020 were more than 1.5× the award). Award counts are essentially
  unchanged.
- The build **fails** (publishing nothing) if the data look broken: too few edges or
  municipalities, a municipal tender without a code, or no award in the last 6 months.

## Monthly update (GitHub Actions)

`.github/workflows/update-procurement-network.yml` in the **website repo** runs on
the 5th of every month (12:00 UTC) and on demand (*Actions* tab → *Update
procurement network app* → *Run workflow*):

1. downloads the latest yearly archives (only the 6 needed tables),
2. runs `build_app_data.R`, exports the shinylive site, re-injects the analytics beacon,
3. replaces `procurement-network/` and **opens a pull request** with a short summary
   (data range, counts). **Nothing goes live until you merge it.**

The pipeline code the Action runs is a copy in the website repo's
`_procurement-network-src/` (Jekyll ignores folders that start with `_`, so it is not
published). After you change `app.R` or a script here, run
`scripts/sync_to_site_repo.sh` and commit the copy.

One-time setting: website repo → *Settings* → *Actions* → *General* → *Workflow
permissions* → tick **Allow GitHub Actions to create and approve pull requests**.
Failed runs email the repo owner. (GitHub pauses scheduled workflows in a repo that has
had no activity for 60 days; merging the monthly PR counts as activity.)

## Running things locally

**Everything, by hand** (downloads ~1.8 GB, writes `data/raw/app_tables/`; ~15 min):
```bash
scripts/update_app.sh            # or: scripts/update_app.sh 2025 2026
```
**Only the data** (from an already-downloaded folder):
```bash
Rscript scripts/build_app_data.R data/raw/app_tables
```
**Preview the app** while editing (plain Shiny, instant reloads):
```bash
Rscript -e 'shiny::runApp("shiny/procurement-network")'
```
**Preview the exported static site** (shinylive needs HTTP and a browser with service
workers):
```bash
Rscript -e 'shinylive::export("shiny/procurement-network", "shiny/_site")'
cd shiny/_site && python3 -m http.server 8000     # then open http://localhost:8000
```
The first load takes 30–90 s while the browser downloads the R runtime (cached after).

## Notes
- The export is ~105 MB (it was ~79 MB before the map): `leaflet` brings the
  `terra`/`raster` packages into the browser runtime. Most files are identical month to
  month, so git history grows only by the few files that change (the app data).
- `scripts/build_tender_bidder.R`, `scripts/prep_network_data.R` and
  `scripts/download_guatecompras.py` are the old pipeline. The app no longer uses
  them.
- Map boundaries: OCHA / CONRED 2019 (`gtm_adm_ocha_conred_2019_SHP`, adm2 layer).
