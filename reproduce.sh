#!/usr/bin/env bash
# Run bash reproduce.sh --help for dependencies and options.
set -euo pipefail
usage() {
    cat <<'HELP'
bash reproduce.sh [--analysis-only] [--strict]
Default: rebuild offline into build/ using the frozen inputs in data/.
         Export the six quantitative tables (1, A1–A5) as CSV and seven
         vector figures (1–5, A1–A2). Tables 2–5 are qualitative exhibits.
--analysis-only    Run all calculations and table checks, skip plotting.
--strict           Also match reference output bytes and, when plotting,
                   vector drawing commands. These can be version-sensitive.

Use Python 3.12 (python3 -m pip install -r requirements.txt) and R 4.5.0.
Plotting tested on Debian 13 with ggplot2 3.5.1, gtable 0.3.6, Cairo 1.18.4,
Pango 1.56.3 and Times New Roman. See data/SOURCES.md for snapshot dates
and optional upstream downloads. No confidential keys needed.
HELP
}
strict=0
analysis_only=0
while (( $# )); do
    case "$1" in
      --strict) strict=1 ;;
      --analysis-only) analysis_only=1 ;;
      --help|-h) usage; exit 0 ;;
      *) usage >&2; exit 2 ;;
    esac
    shift
done
root="$(cd "$(dirname "$0")" && pwd)"
cd "$root"
export TZ=UTC PYTHONUTF8=1 PYTHONDONTWRITEBYTECODE=1 OPENBLAS_NUM_THREADS=1
unset PYTHONOPTIMIZE
# Match the paper's sort order, decimal separator and date abbreviations.
if LC_ALL=C.UTF-8 locale charmap 2>/dev/null | grep -qi 'utf-8'; then
    export LC_ALL=C.UTF-8
fi
for tool in python3 Rscript; do
    command -v "$tool" >/dev/null || { usage >&2; exit 1; }
done
if (( ! analysis_only )); then
    if command -v fc-match >/dev/null; then
        fc-match -f '%{family}' "Times New Roman" | grep -Fq 'Times New Roman' || {
            echo 'Times New Roman is required for the publication plots.' >&2; exit 1; }
    fi
fi

# A previous run cannot supply a missing intermediate, table or graphic.
work="$(mktemp -d "$root/.run.XXXXXXXX")"
trap 'rm -rf -- "$work"' EXIT
cp -R code checks data "$work/"
cd "$work"
mkdir audit outputs figures
python3 -c 'import sys, pandas, numpy, xlrd, fitz; print("Python",sys.version.split()[0], "pandas", pandas.__version__, "numpy", numpy.__version__, "xlrd", xlrd.__version__, "PyMuPDF", fitz.VersionBind)' > audit/environment.txt
Rscript --vanilla -e 'print(sessionInfo()); print(grSoftVersion())' >> audit/environment.txt

run() {
    python3 code/check_files.py inputs
    python3 code/check_inputs.py
    python3 code/build_releases.py
    python3 code/check_files.py derived
    python3 code/check.py
    python3 code/audit_qwen.py
    python3 code/audit_us_sizes.py
    Rscript --vanilla code/estimate.R
    python3 code/audit_release_dates.py
    python3 code/revision_checks.py
    Rscript --vanilla code/supplement.R
    python3 code/supplement.py
    python3 code/check_tables.py
    python3 code/check_files.py tables
    if (( analysis_only )); then
        Rscript --vanilla code/figures.R --prepare-only
        python3 code/verify.py --analysis-only
    else
        Rscript --vanilla -e 'print(packageVersion("ggplot2")); print(packageVersion("gtable"))' >> audit/environment.txt
        Rscript --vanilla code/figures.R
        python3 code/verify.py
    fi
    if (( strict )); then
        python3 code/check_files.py outputs
        if (( ! analysis_only )); then python3 code/compare_figures.py; fi
    fi
}
run 2>&1 | tee audit/run.log
# Only put this run's generated files in the results directory.
mkdir -p result/data
mv data/{panel,analysis_keys,releases_enriched,shenzhen_awards}.csv result/data/
mv outputs tables audit result/
if (( ! analysis_only )); then mv figures result/; fi
target="$root/build"
if (( analysis_only )); then target="$root/build/analysis-only"; fi
mkdir -p "$target"
cp -R result/. "$target/"
echo "Verified results written to $target"
