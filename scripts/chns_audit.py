# CHNS Research Harness - Task 01: audit all raw files
# Date: 2026-06-02
# Adapted for local project structure

import sys
import datetime
from pathlib import Path

import pyreadstat
import pandas as pd

PROJECT_ROOT = Path(__file__).resolve().parent.parent
RAW_ROOT = PROJECT_ROOT / "data" / "raw" / "chns_raw"
LOG_DIR = PROJECT_ROOT / "logs"
REPORTS_DIR = PROJECT_ROOT / "reports"

LOG_DIR.mkdir(parents=True, exist_ok=True)
REPORTS_DIR.mkdir(parents=True, exist_ok=True)

LOG_FILE = LOG_DIR / "chns_audit.log"
log = open(LOG_FILE, "w", encoding="utf-8")

def audit_file(path: Path) -> dict:
    try:
        if path.suffix.lower() == ".sas7bdat":
            df, meta = pyreadstat.read_sas7bdat(str(path), metadataonly=False)
        elif path.suffix.lower() == ".dta":
            df, meta = pyreadstat.read_dta(str(path))
        else:
            return None

        df.columns = [c.upper() for c in df.columns]
        n_rows, n_cols = df.shape
        labels = getattr(meta, "column_names_to_labels", {}) or {}

        col_info = []
        for col in df.columns:
            n_missing = int(df[col].isna().sum())
            pct_missing = round(100.0 * n_missing / n_rows, 2) if n_rows > 0 else 0.0
            label = labels.get(col, "")
            col_info.append({
                "variable": col,
                "label": str(label)[:120],
                "dtype": str(df[col].dtype),
                "n_missing": n_missing,
                "pct_missing": pct_missing,
            })

        return {
            "file": str(path.relative_to(RAW_ROOT)),
            "n_rows": n_rows,
            "n_cols": n_cols,
            "columns": col_info,
        }
    except Exception as exc:
        print(f"FAILED {path.name}: {exc}")
        return {"file": str(path.relative_to(RAW_ROOT)), "error": str(exc)}


def main():
    print(f"START audit - scanning {RAW_ROOT}")
    log.write(f"START audit - scanning {RAW_ROOT}\n")

    extensions = {".sas7bdat", ".dta"}
    data_files = sorted(
        p for p in RAW_ROOT.iterdir() if p.suffix.lower() in extensions
    )
    print(f"Found {len(data_files)} data files")
    log.write(f"Found {len(data_files)} data files\n")

    results = []
    for fp in data_files:
        print(f"Auditing: {fp.name}...", end=" ", flush=True)
        info = audit_file(fp)
        if info:
            results.append(info)
            if "error" not in info:
                print(f"{info['n_rows']:,} rows x {info['n_cols']} cols")
                log.write(f"{fp.name}: {info['n_rows']:,} rows x {info['n_cols']} cols\n")
            else:
                print(f"ERROR: {info['error']}")
                log.write(f"{fp.name}: ERROR - {info['error']}\n")

    # Write audit report
    ts = datetime.datetime.now().strftime("%Y-%m-%d %H:%M:%S")
    lines = [
        f"# CHNS Audit Report\n\n",
        f"**Generated:** {ts}  \n",
        f"**Total files scanned:** {len(results)}  \n\n",
        "---\n\n",
    ]

    total_rows = 0
    for r in results:
        lines.append(f"## {r['file']}\n\n")
        if "error" in r:
            lines.append(f"**ERROR**: {r['error']}\n\n")
            continue
        lines.append(f"- **Rows:** {r['n_rows']:,}  \n")
        lines.append(f"- **Columns:** {r['n_cols']}  \n\n")
        total_rows += r['n_rows']

        lines.append("| Variable | Label | Dtype | N Missing | % Missing |\n")
        lines.append("|----------|-------|-------|----------:|-----------:|\n")
        for c in r["columns"]:
            label_esc = c['label'].replace('|', '/')
            lines.append(f"| {c['variable']} | {label_esc} | {c['dtype']} | {c['n_missing']:,} | {c['pct_missing']}% |\n")
        lines.append("\n---\n\n")

    # Summary
    lines.append("## Summary\n\n")
    lines.append(f"**Total files:** {len(results)}  \n")
    lines.append(f"**Total rows across all files:** {total_rows:,}  \n")
    lines.append(f"**Data period:** 1989-2015 (10 waves)  \n")
    lines.append(f"**Format:** SAS (.sas7bdat)  \n\n")

    report_path = REPORTS_DIR / "chns_audit_report.md"
    report_path.write_text("".join(lines), encoding="utf-8")
    print(f"\nAudit report written to {report_path}")
    log.write(f"\nAudit report written to {report_path}\n")
    print("SUCCESS")
    log.write("SUCCESS\n")
    log.close()


if __name__ == "__main__":
    try:
        main()
    except Exception as exc:
        print(f"FATAL: {exc}")
        log.write(f"FATAL: {exc}\n")
        log.close()
        sys.exit(1)
