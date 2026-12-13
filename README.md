# LHF2 RAT — LGU quick-summary dashboard (R Shiny)

A quick, easy-to-read update of the latest Rapid Assessment Tool (RAT) results for
each LGU: one page plus a short "how to read it" page. LGUs who want a deep dive
can request the **full report**, modelled on the Naga City report of 12 Nov 2026.

| | Dashboard (this app) | Full report (on request) |
|---|---|---|
| Purpose | Quick synthesis, self-serve | Deep dive with the team |
| Length | 1 page + 1 page guide | 15–20 pages |
| Content | Section averages, all answers in one chart, up to 4 key points, 3 questions to discuss | Every item, group comparisons and sensitivity checks, SHF analysis, PCB / 5Ps+I reading, records to check |

## 1. Run it on your computer

```r
install.packages(c("shiny", "bslib", "dplyr", "tidyr", "readxl", "ggplot2",
                   "stringdist", "base64enc", "htmltools", "googlesheets4"))
```
Put `Online Rapid Assessment Tool Responses.xlsx` in `data/`, open `app.R` in RStudio, click **Run App**.
With no access codes set up, the app opens straight into the team view.

Copying `RAT_Processing_fixed.Rmd` into this folder is optional: the app then reads
the LGU name overrides straight from it, so new spellings are added in one place.

## 2. Keep the responses up to date (recommended: live Google Sheet)

The RAT form already writes to a Google Sheet. Connect the app to it once, and every
new response appears automatically (the app re-reads the sheet at most every
60 minutes; the team view also has a **Get latest responses** button).

One-time setup (about 15 minutes):
1. In Google Cloud Console: create a project → enable the **Google Sheets API** →
   create a **service account** → Keys → **Add key (JSON)** → download it.
2. Open the responses Google Sheet → **Share** → add the service account's email
   (ends in `iam.gserviceaccount.com`) as **Viewer**.
   If your Google Workspace blocks sharing outside the organisation, ask the
   administrator to allow this one address.
3. Save the key as `secrets/service_account.json`, copy
   `secrets/settings_TEMPLATE.txt` to `secrets/settings.txt`, and fill in
   `RAT_SHEET_ID` (the long code in the sheet's URL) and `RAT_TEAM_CODE`.

Names, designations and all written comments are removed the moment data is read,
so they never reach the app or the hosting server.

**No Google connection?** Download the responses as .xlsx into `data/`, run
`source("prepare_extract.R")` (makes a de-identified copy), then redeploy.

## 3. Share it at a URL

**Give each LGU its own access code** before sharing anything:
`source("make_access_codes.R")` writes `data/access_codes.csv`, with one 6-character
code per LGU. With its code, an LGU sees only its own summary and the guide. The team
code (`RAT_TEAM_CODE`) gives access to every LGU and the team tabs. Re-running the
script keeps existing codes and only adds codes for new LGUs.

**Recommended host: Posit Connect Cloud** (free plan; Posit is moving
shinyapps.io users here).
1. Create an account at connect.posit.cloud.
2. Publish, either:
   - from RStudio (2026.04 or newer): **Publish** button → Posit Connect Cloud; or
   - from GitHub: push this folder to a repository, then in Connect Cloud
     Publish → Shiny → pick the repo and `app.R`.
   The `.gitignore` and `.rscignore` files keep raw responses, keys and codes out.
3. In the content's settings, add these **environment variables** instead of
   uploading secrets: `RAT_SHEET_ID`, `RAT_SA_KEY_JSON` (paste the whole key
   file), and `RAT_TEAM_CODE`. Keep LGU codes in a private Google Sheet
   (`RAT_CODES_SHEET_ID`, shared with the same service account) so they never
   sit in the repository. The team can also add or change codes there without
   redeploying.

**Alternative: shinyapps.io.** Run `rsconnect::setAccountInfo(...)` once (from
Account → Tokens), then `source("deploy.R")`. It uploads only the files the app
needs, never the raw workbook. The free plan allows 25 active hours a month and has
no password protection, which the access codes stand in for.

Either way the link looks like `https://<account>.<host>/lhf2-rat-summary/`.
Send each LGU the link plus its code.

## Rules built in (mirror, not grade)

- Simple averages; "Don't know", "N/A" and blanks are left out, never counted as zero.
- No overall score, readiness label or ranking (the other-LGU average is team-only).
- Respondents appear only as Health vs. other offices, and only when each group has 3 or more people.
- SHF items are kept out of "Seen as strongest"; for municipalities and component
  cities, Section C is faded and labelled as their view of the province's fund.

## Differences from RAT_Processing_fixed.Rmd

- Unweighted averages (LGU readers can recompute them). These reproduce every item and
  group figure in the Naga report.
- Hospital respondents of an HUC/ICC stay with the city (`keep_hospital_in_city_system`).
- Team judgment calls on groups live in `data/respondent_group_overrides.csv`.

## Files

```
app.R                  App: sign-in, LGU view, team view
R/rat_core.R           Settings, LGU matching (from the pipeline), scoring
R/rat_text.R           All LGU-facing wording (key points, questions, guide)
R/rat_page.R           Chart and A4 page layout
R/data_source.R        Google Sheet / extract / workbook; access codes
R/lgu_overrides.R      Fallback copy of the pipeline's name overrides
prepare_extract.R      Make a de-identified extract (no-Google option)
make_access_codes.R    Create per-LGU access codes
deploy.R               Publish to shinyapps.io
secrets/               settings.txt and key (never share; template included)
data/                  crosswalk, group overrides, PSGC lookup (+ your data)
```
