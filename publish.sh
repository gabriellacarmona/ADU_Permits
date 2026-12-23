#!/bin/bash
# Re-knit the report, password-protect it, and push to GitHub (run from repo root).
# Usage: ./publish.sh "commit message"      (message optional)
# The report passphrase is read from .report_password (gitignored) or $ADU_REPORT_PW.
set -e
PW="${ADU_REPORT_PW:-$(cat .report_password 2>/dev/null || true)}"
if [ -z "$PW" ]; then echo "No passphrase: put it in .report_password or set ADU_REPORT_PW"; exit 1; fi

# The shared copy never holds an address or APN (the study publishes nothing smaller than a census tract)
Rscript -e 'rmarkdown::render("adu_permit_pipeline.Rmd", output_file = "report_plain.html", params = list(list_addresses = FALSE))'
if grep -q 'id="mailing-list-data"' report_plain.html; then echo "Stopped: the page to publish contains the mailing list."; exit 1; fi
if git ls-files | grep -q '^survey_lists/'; then echo "Stopped: survey_lists/ is tracked by git."; exit 1; fi

# encrypt: visitors to the Pages link must enter the passphrase (staticrypt: npm i -g staticrypt)
staticrypt report_plain.html -d docs --password "$PW" --remember 30 \
  --template-title "LA ADU Permits Report"
mv -f docs/report_plain.html docs/index.html

git add -A
git commit -m "${1:-Update ADU permit analysis}"
git push
echo "Pushed. The password-protected site updates within a minute or two."
