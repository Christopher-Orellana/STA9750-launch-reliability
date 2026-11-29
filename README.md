# Commercial vs. Government Rocket Launch Reliability

Team Rocket \| STA 9750 \| Baruch College \| Fall 2026

## Our question

From 2000-2025, how does launch reliability differ between commercial and government providers, and what factors help explain the difference?

Reliability means successful launches divided by all launches with a success, failure, or partial-failure outcome. Unresolved outcomes are excluded.

## Start your SQ here

Use `master_launches_2000_2025_gcat.csv` from the [shared data repository](https://github.com/nd-10036/STA9750-launch-reliability-data). This is the merged LL2 + GCAT file for all five analyses. Each row is one launch. The LL2-only master is an intermediate file.

1. Open your individual STA9750 R project. Put the CSV in `data/project/` and add `data/project/` to that project's `.gitignore`. The shared team repo already ignores `data/`.
2. Add Nastassjia's shared setup chunks to your report in order: package setup, `team-pipeline`, then `load-data`. The Rocket theme is optional. Her loader checks the local copy first, then the data repo, then the pipeline in scripts 01–03. Access to the private data repo requires a collaborator invitation. For an offline analysis, use the local snapshot.
3. Apply the shared rules below before any question-specific filters. Keep the original sector column so the change can be audited.

```r
# After running the shared setup chunks, load the team's joined launch data.
master <- get_launch_file("master_launches_2000_2025_gcat.csv")
# If your copy of the helper returns a file path, read the CSV at that path.
if (is.character(master) && length(master) == 1L) {
  master <- readr::read_csv(master, show_col_types = FALSE)
}
stopifnot(is.data.frame(master), !anyNA(master$launch_id), !anyDuplicated(master$launch_id))

baseline <- master |>
  dplyr::mutate(
    analysis_sector = dplyr::if_else(provider_id %in% "191", "government", sector),
    success = outcome == "success"
  ) |>
  dplyr::filter(analysis_eligible, analysis_sector %in% c("commercial", "government"))

# First run each comparison on baseline, then repeat it without SpaceX (provider 121).
without_spacex <- baseline |> dplyr::filter(!provider_id %in% "121")
baseline |> dplyr::count(analysis_sector, outcome)
```

**Snapshot check, before SQ filters.** The joined file has 2,959 launches. Keep suborbital, test, and maiden flights. Exclude 76 unknown-sector launches from the two-sector comparison. Move the 38 flights of provider 191 (United Space Alliance) to government. Use the provider ID because another Shuttle flight has a different provider. A partial failure counts in the denominator and remains a separate outcome.

| Analysis sector | Success | Partial failure | Failure | Total |
| --- | ---: | ---: | ---: | ---: |
| Commercial | 1,476 | 13 | 68 | 1,557 |
| Government | 1,252 | 6 | 68 | 1,326 |

With SpaceX excluded, the commercial group has 872 successes in 938 launches. The government count stays at 1,252 in 1,326. These are checks against the presentation snapshot. A fresh API rebuild can differ.

## Our plan

1.  Use the Launch Library 2 production API to download launches, agencies, and rocket configurations.
2.  Create one shared source table for each of those three datasets, then join them into shared launch tables.
3.  Keep available launch history through 2025 to calculate rocket experience, then use the 2000-2025 subset for our main comparisons.
4.  Agree as a team on outcome and provider classifications and check data quality.
5.  Join the study-window table to GCAT, preserving one row per launch.
6.  Each member uses the shared tables to answer their question, adds their code and Quarto analysis to their own folder, and contributes findings to the group summary.

The shared R pipeline is implemented. It downloads production data, preserves the
original responses, and creates CSVs for the team. A complete source manifest and
master manifest mark successful runs; sample files are not the finished dataset.

## Each person's part

| Team member | Focus | Analysis folder | Planned working table |
|------------------|------------------|------------------|------------------|
| Nevena Kolarevic | Compare outcomes for similar missions and describe failure type and severity. | analysis/sq1_nevena_outcome_rates/ | sector_outcome_rates.csv |
| Nastassjia Durand | Compare the gap across years, countries, and new providers. | analysis/sq2_nastassjia_change_over_time/ | gap_by_year.csv |
| Kelly Kim | Compare outcomes and failure types as configurations gain experience. | analysis/sq3_kelly_launch_experience/ | vehicle_experience.csv |
| Andrew Wilber | Compare failure concentration, design flight counts, and recurring problems. | analysis/sq4_andrew_failure_concentration/ | config_failures.csv |
| Christopher Orellana | Compare provider and same-design recovery in days and launches, by sector and failure type; retain censored cases. | analysis/sq5_christopher_recovery_after_failure/ | return_to_flight.csv |

The working table names above are suggested outputs. Each member can add their own .qmd files and question-specific code within their analysis folder. Save derived working tables in data/processed/question_tables/. Coordinate changes to shared data preparation so everyone uses consistent inputs.

## Where files go

| Folder | Purpose |
|------------------------------------|------------------------------------|
| R/ | Reusable R functions for the whole team. |
| scripts/ | Shared scripts to download production data and build tables. |
| data/raw/production/ | Original API responses, separated into launches, agencies, and launcher_configurations. |
| data/raw/gcat/ | GCAT launch list (J. McDowell), downloaded by script 03 if missing. |
| data/processed/source_tables/ | Five source tables, two supporting tables, and download/completion records. |
| data/processed/combined_launch_tables/ | Joined launch tables for full history and the 2000-2025 study window. |
| data/processed/question_tables/ | Working tables for each person's question. |
| analysis/shared_data_quality/ | Checks used by everyone, including missingness and classification checks. |
| analysis/ | Each person's Quarto analysis in their named folder. |
| docs/ | HTML reports generated by Quarto. |

## Working together

- Open launch-reliability.Rproj in RStudio. Use here::here() for paths so code works on other computers.
- Add your work on a branch and submit a pull request for review.
- Keep download and table-building steps reproducible in code. The scripts create needed data folders.
- The entire data/ folder is ignored by Git, including its placeholders. Use the team data repository linked above for the shared snapshot. The source and master manifests verify the LL2 files they list.
- Never commit API keys. Use a local .Renviron file if needed.
- Report launch counts, missing values, and uncertainty alongside comparisons.
- Each final individual_report.qmd belongs in that person's STA9750-2026-FALL repository. This repository supports shared team work.

## Running the pipeline

Open launch-reliability.Rproj in RStudio first. Use R 4.1 or newer. The scripts
install missing packages from CRAN and load them. Internet access is needed for
package installation and downloading. Joining already-downloaded tables is local.

If using an API key, copy .Renviron.example to .Renviron, add the key locally,
and leave LL2_USE_DEV=false. Never put a key in R code, a URL, or GitHub. An API key
is optional. This pipeline refuses development mode to keep the shared snapshot
strictly production data.

Run these commands in the R console, one after the other:

```r
# Download all pages and create the seven source/supporting CSVs.
source("scripts/01_pull_data.R")

# Check and join local CSVs, then create the two master launch tables.
source("scripts/02_build_master_tables.R")

# Download GCAT if missing, then join it to the 2000-2025 master.
source("scripts/03_join_gcat.R")
```

The three source() paths are relative to the open project. Inside the scripts,
here::here() constructs project-relative paths. No computer-specific paths are used.

For a small test, use the RStudio Terminal:

```sh
Rscript scripts/01_pull_data.R --sample
```

This takes at most one page from each endpoint and writes only to
data/processed/sample/source_tables/. It does not publish a full-data completion
marker. The build script refuses incomplete inputs. On systems where Rscript is
not on PATH, set sample_only to TRUE in script 01 for a test, then restore its
original expression before the full run.

## Downloads, waiting, and resuming

- One downloader is shared by all five endpoints. Do not run two copies at once.
- Without a key, it makes at most 15 recorded requests in a rolling hour and waits
  when that budget is used. HTTP 429 responses can add more waiting if other API
  use shares your quota. A full download can take several hours.
- Each successful page is saved as an RDS file containing the original JSON text,
  its request URL, and its UTC retrieval time. This is a cache, not a flattened CSV.
- Each endpoint folder in data/raw/production/ has progress.csv with downloaded
  records, the reported total, and whether pagination finished.
- Stop with RStudio's Stop button or Ctrl+C in a terminal. Run script 01 again to
  reuse cached pages and continue. Cached pages do not spend additional API calls.
- Normal stops release the download lock. After a computer crash, first confirm
  that no downloader is running, then remove only the folder
  data/raw/production/download.lock before restarting.
- A normal rerun reuses the same cached snapshot. It does not refresh it. If a new
  snapshot is needed, preserve the old data first and coordinate the refresh with
  the team. Do not mix old and new pages or casually delete request_times.rds,
  which remembers the recent request budget.
- The downloader stops on duplicate IDs, changing page totals, unexpected field
  structures, or repeated pagination links. These require investigation, not
  silently dropping rows. Fixed ordering and checks help, but the API can still
  change during a long pull; the cache records when each page was retrieved.

## Endpoints and generated tables

The first three endpoints use mode=detailed and limit=100. The two reference
endpoints use limit=100. The launch request has no lower date bound and uses
net__lt=2026-01-01T00:00:00Z, preserving all of December 31, 2025 in UTC. It explicitly
includes LL2's available suborbital records so the team can decide study scope;
this does not imply complete coverage of suborbital launches.

All seven files below go in data/processed/source_tables/:

| File | Source | One row represents |
| --- | --- | --- |
| launches.csv | /2.3.0/launches/previous/ | One launch with original status, mission, orbit, date precision, and failure text. |
| agencies.csv | /2.3.0/agencies/ | One agency and its agency-type ID. |
| launcher_configurations.csv | /2.3.0/launcher_configurations/ | One configuration, including placeholder/reusable flags and maiden-flight date. |
| launch_statuses.csv | /2.3.0/config/launch_statuses/ | One official status ID, name, and description. |
| agency_types.csv | /2.3.0/config/agency_types/ | One official agency-type ID and name. |
| configuration_families.csv | Extracted from configurations | One configuration-to-family relationship; multiple families are preserved. |
| launch_stage_recovery.csv | Extracted from detailed launches | One recorded stage flight, with booster reuse and landing information. |

Source publication happens only after all endpoints finish and validation passes.
source_manifest.csv records each output's row count and MD5 checksum.
download_summary.csv records the requested URLs and pagination completion. These
small audit files are additional to the nine analysis tables, not new datasets.

Script 02 checks the source checksums and writes these two files in
data/processed/combined_launch_tables/:

- master_launches_all_history_through_2025.csv: one row per launch in available
  history, with joined metadata, classifications, and observed experience.
- master_launches_2000_2025.csv: the study-window subset, created after experience
  is calculated. Unresolved outcomes remain present with analysis_eligible=FALSE.

master_manifest.csv records their checksums and the source manifest checksum.
The optional failure_evidence.csv and the five SQ working tables are not created
by this pipeline. The team will build these when their definitions are agreed.

Script 03 checks master_manifest.csv, downloads GCAT if missing, matches each
LL2 launch to GCAT (exact designator, then same UTC day with one candidate,
then documented manual matches), and writes these files in
data/processed/combined_launch_tables/:

- master_launches_2000_2025_gcat.csv: the study-window master with GCAT columns
<<<<<<< HEAD
  added (launch tag, GCAT outcome, failure code, service code). The known duplicate is removed, and unmatched launches are retained.
=======
  added (launch tag, GCAT outcome, failure code, service code). All LL2 rows are kept.
>>>>>>> 1663055f46e66de80b175e8c26e26f6e5d5aeeea
- gcat_lookup.csv: one row per matched launch (launch_id to GCAT Launch_Tag).
- ll2_corrections.csv: LL2 rows dropped or corrected, with the reason.

Manual matches were checked against the 2026-10-24 GCAT snapshot. GCAT data:
J. McDowell, planet4589.org/space/gcat (CC-BY, credit required).

## Understanding the joins

| Launch/source column | Lookup column | Information added |
| --- | --- | --- |
| launches.provider_id | agencies.agency_id | Provider details and agency_type_id. |
| agencies.agency_type_id | agency_types.agency_type_id | Official agency-type label. |
| launches.rocket_config_id | launcher_configurations.config_id | Configuration details. |
| launches.status_id | launch_statuses.status_id | Official outcome label and description. |

The code uses left_join() so unmatched launches are retained. Each lookup must
have a unique key, and each launch can match at most one lookup row. Duplicate keys
stop the build; unmatched provider/configuration records are flagged for review.
The number of rows must stay the same and launch IDs must remain unique.

Families and stages are not automatically joined onto the launch master: multiple
rows per configuration or launch would inflate launch counts. Join or summarize
these supporting tables deliberately for the relevant SQ.

## Shared definitions and limitations

- Official Launch Successful maps to success; Launch Failure to failure; Launch
  was a Partial Failure to partial_failure. Other statuses map to other and are
  excluded from rates using analysis_eligible. Original labels are retained.
- Government and Commercial agency labels map to government and commercial.
  Private, Multinational, Educational, Unknown, and missing types remain unknown.
  Do not silently combine Private with Commercial. Team-approved provider-ID
  exceptions belong in sector_overrides in R/classify.R, with a written reason, when changing the LL2 input. For this analysis snapshot, apply the agreed provider-191 rule after loading as shown above.
- Sector reflects the downloaded agency snapshot, not reconstructed historical
  ownership. A government customer does not make its commercial provider government.
- prior_flights counts strictly earlier records with terminal launch outcomes for
  the same known, non-placeholder configuration. It is observed history, not a
  guarantee of lifetime experience. API aggregate totals are not used as predictors
  because they can include launches after the flight being analyzed.
- flight_number is missing for unresolved outcomes and same-time ties. Tied
  timestamps have the same prior_flights count rather than an invented order.
  experience_order_uncertain flags coarse/missing date precision or timestamp
  ties; prior_unresolved_records flags earlier unresolved records. Earlier date
  uncertainty can also affect the true ordering, so inspect the history before SQ3.
- Terminal outcomes are a working proxy for completed attempts. Ground incidents,
  test flights, and ambiguous historical entries require review before a final
  attempt definition is claimed. Scope and historical coverage are team decisions.
- config_reusable describes the design; reused and launcher_flight_number in the
  stage table describe a particular piece of hardware. They are not interchangeable.
- recovery_outcome distinguishes success, failure, not_attempted, and unknown.
  Missing stage records do not establish that recovery was not attempted. A failed
  landing does not change the original launch outcome.
- The master does not decide whether a failure recovered. SQ5 must construct
  explicit censored observations, define the provider/family grouping, and state
  its observation cutoff. Multiple family memberships must not double-count launches.

## Quality checks and loading data for analysis

Script 02 writes data/processed/quality_checks/ with missingness, sector/outcome
counts, yearly counts, records requiring review, and configuration-history coverage.
Review these before analyzing. A first observed flight later than a stated maiden
date can indicate missing history; the maiden date itself may also be uncertain.

These reports describe the LL2 build. For your individual analysis, use the GCAT-joined file and verify the sector counts in **Start your SQ here**. Each teammate owns their SQ calculations, uncertainty estimates, visualization, and interpretation.
