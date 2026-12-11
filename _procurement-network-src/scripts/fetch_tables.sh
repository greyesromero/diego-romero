#!/usr/bin/env bash
# =============================================================================
# fetch_tables.sh — download the yearly GuateCompras OCDS archives from the Open
# Contracting Partnership data registry and extract ONLY the tables that the app
# needs. Each archive is deleted right after extraction, so the disk never holds
# more than one 200-400 MB archive at a time (the 6 extracted tables are ~1/3 of
# the full archive).
#
# Usage:  scripts/fetch_tables.sh <raw_dir> [year ...]
#   raw_dir  where to write YEAR/table.csv (e.g. data/raw/csv)
#   years    default: 2020 up to the current year. A year whose file does not
#            exist yet (e.g. the first days of January) is skipped.
#
# Source: https://data.open-contracting.org/en/publication/142  (mirror of
#         https://ocds.guatecompras.gt/descarga-datos, CC BY 4.0, updated daily)
# =============================================================================
set -euo pipefail

RAW="${1:?usage: fetch_tables.sh <raw_dir> [year ...]}"; shift || true
TABLES=(main bids_details bids_details_tenderers awards awards_suppliers parties)
BASE="https://data.open-contracting.org/en/publication/142/download"

if [ "$#" -gt 0 ]; then YEARS=("$@"); else
  YEARS=(); for ((y = 2020; y <= $(date +%Y); y++)); do YEARS+=("$y"); done
fi
mkdir -p "$RAW"
TMP="$(mktemp -d)"; trap 'rm -rf "$TMP"' EXIT

ok=0
for y in "${YEARS[@]}"; do
  echo ">> $y: downloading"
  if ! curl -fL --retry 3 --retry-delay 15 --silent --show-error \
         -A "Mozilla/5.0 (compatible; research-scraper/1.0)" \
         -o "$TMP/$y.tar.gz" "$BASE?name=$y.csv.tar.gz"; then
    echo "   $y: not available (skipped)"; rm -f "$TMP/$y.tar.gz"; continue
  fi
  rm -rf "${RAW:?}/$y"                         # drop a stale extraction
  members=(); for t in "${TABLES[@]}"; do members+=("$y/$t.csv"); done
  tar -xzf "$TMP/$y.tar.gz" -C "$RAW" "${members[@]}"
  rm -f "$TMP/$y.tar.gz"
  echo "   $y: extracted $(du -sh "$RAW/$y" | cut -f1)"
  ok=$((ok + 1))
done

[ "$ok" -gt 0 ] || { echo "ERROR: no year could be downloaded" >&2; exit 1; }
echo ">> Done: $ok year(s) in $RAW"
