#!/usr/bin/env bash
set -euo pipefail
cd "$(dirname "$0")/../.."

inputs=(Full_Employment_Dataset.csv Solar_Employment_Full_Project.R)
input_hashes_before=$(shasum -a 256 "${inputs[@]}")
for script in 01_descriptive.R 02_regressions.R 03_figures.R 04_validate_models.R; do
  Rscript --vanilla "code/presentation/$script"
done

if command -v latexmk >/dev/null 2>&1; then
  latexmk_bin=$(command -v latexmk)
elif [[ -x "$HOME/Library/TinyTeX/bin/universal-darwin/latexmk" ]]; then
  latexmk_bin="$HOME/Library/TinyTeX/bin/universal-darwin/latexmk"
  export PATH="$(dirname "$latexmk_bin"):$PATH"
else
  echo "latexmk is required. Install a TeX distribution with Beamer." >&2
  exit 1
fi
mkdir -p slides/build
(
  cd slides
  "$latexmk_bin" -pdf -interaction=nonstopmode -halt-on-error -file-line-error -outdir=build presentation.tex
)
cp slides/build/presentation.pdf slides/solar_employment.pdf
input_hashes_after=$(shasum -a 256 "${inputs[@]}")
[[ "$input_hashes_before" == "$input_hashes_after" ]] || { echo "Original inputs changed during the build." >&2; exit 1; }
printf '%s\n' "$input_hashes_after" > slides/build/input_sha256.txt
echo "Created slides/solar_employment.pdf. Original inputs verified unchanged."
