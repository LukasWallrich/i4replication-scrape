#!/bin/sh
# Refresh the record of what the FLoRA entry sheet's "reproduction list" tab
# currently holds, which export_flora_sheet.R checks new rows against.
#
#   sh refresh_sheet_state.sh
#
# Writes recode_outcomes/sheet_existing_doi_o.txt and sheet_existing_ids.txt.
set -e
dir=$(cd "$(dirname "$0")" && pwd)
sheet=1yxdCTETI-xa1HwblWtmo9S8RszKe_9i14RBjXz0uTFE
tmp=$(mktemp)
/opt/homebrew/bin/gws sheets +read --spreadsheet "$sheet" \
  --range "reproduction list!A1:C5000" --format json > "$tmp"
head -c 40 "$tmp" | grep -q '{' || { echo "not JSON: $tmp" >&2; exit 1; }
python3 - "$tmp" "$dir" <<'PY'
import json, sys, os
rows = json.load(open(sys.argv[1]))["values"]
col = lambda r, c: r[c].strip() if len(r) > c else ""
ids  = [col(r, 0) for r in rows[1:] if col(r, 0)]
dois = [col(r, 2) for r in rows[1:] if col(r, 2)]
rec = os.path.join(sys.argv[2], "recode_outcomes")
open(os.path.join(rec, "sheet_existing_ids.txt"), "w").write("\n".join(ids) + "\n")
open(os.path.join(rec, "sheet_existing_doi_o.txt"), "w").write("\n".join(dois) + "\n")
print(f"tab holds {len(ids)} rows; wrote {len(dois)} doi_o values")
PY
rm -f "$tmp"
