#!/usr/bin/env bash

### Render this repo's code as a pdf file for reading.
### The repo is the parent of this script's directory; output goes to the current directory.

set -euo pipefail

repo=$(cd "$(dirname "${BASH_SOURCE[0]}")/.." && pwd)
name=$(basename "${repo}")

for cmd in enscript ps2pdf perl; do
    command -v "${cmd}" > /dev/null || { echo "${0##*/}: ${cmd} not found" >&2; exit 1; }
done

version=$(awk '/^ *[^#]/ {print $1; exit}' "${repo}/etc/version.txt")
pdf="${PWD}/${version}.pdf"

## Work from the repo's parent so page headers read massive/lib/... rather than full paths.
cd "$(dirname "${repo}")"

files=()
while IFS= read -r f; do
    files+=("${f}")
done < <(find "${name}/bin" "${name}/etc" "${name}/lib" -type f \
    | grep -Ev '(__pycache__/|\.pyc$|archive/|archive\.(R|txt)$|\.orig$|\.Rhistory$|~$)' \
    | sort)

## To print just a few files, override the list here, e.g.
## files=("${name}/lib/${name}.R" "${name}/lib/auction.R")

## Flag lines too wide for the page.
awk 'length > 99 {print FILENAME ": " $0}' "${files[@]}"

## Drop the newline after each form feed so the next page starts at the top.
## In shell, Python and SQL files the form feed follows # or --, which would print; drop them too.
## perl, not sed: macOS sed reads \f as the letter f, which joins lines and can drop the last.
filter="perl -0pe 's/^[ \t]*(?:#|--)[ \t]*\f/\f/gm; s/\f\n/\f/g' %s"
enscript -2r -M Letter -f Courier6 --filter "${filter}" -o - "${files[@]}" \
    | ps2pdf -sPAPERSIZE=letter - "${pdf}"
