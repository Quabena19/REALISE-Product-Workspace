# REALISE Product Workspace — v0.4.0

Local, facilitator-operated R Shiny workspace for 50–70 expert interviews over 3–6 months. The eight-screen instrument, free-text plasma HIV RNA threshold, and product-specific Section 4 → 5 carry-forward are preserved. This release adds operational safeguards; it does not change the elicitation framework.

## First-time setup on EACH facilitator's computer

1. Install/select **R 4.6.1**. Windows: <https://cran.r-project.org/bin/windows/base/old/4.6.1/>. A separate R installation may coexist with versions used by other projects. If using RStudio, select R 4.6.1 and restart it.
2. Extract this entire project to a writable **local, non-Box/non-OneDrive folder**, for example `C:/REALISE/REALISE_Product_Workspace`. Distribute the same release ZIP to everyone. Do not run the code/package library from Box.
3. Double-click `setup_REALISE.bat`. Confirm installation of the exact versions in `renv.lock`; tests then run. Internet is required for setup. The lockfile includes the complete package dependency closure, not just the three top-level app packages. First-time source compilation may require Rtools if a Windows binary for a pinned package is unavailable.
4. Double-click `run_REALISE.bat`. The app opens locally in the browser; keep its R console open.
5. On **Start**, enter the locally synced Box `Interview_files` folder and the assigned facilitator ID; choose **Save this computer's settings**. The **Browse folders** button works on local Windows R. Paste the full path on other platforms.
6. Complete the mock interview and recovery check in `FACILITATOR_SOP.md` before interviewing an expert.

RStudio alternative, with this project as the working directory:

```r
source("install_packages.R") # explicit confirmation; exact project-local restore
source("validate_project.R")
source("run_app.R")
```

If R or any pinned package differs, startup stops with the installed/required versions and setup instructions. It never updates software during an interview. `install_packages.R` restores to a project-specific library; it does not replace packages used by other projects. Do not run `renv::snapshot()`, `renv::update()` or `update.packages()` in the study project during data collection.

The Windows launchers check standard R installation paths and then PATH. For a nonstandard R installation, use RStudio with R 4.6.1 and the commands above. macOS/Linux users use the same R commands; Windows launchers and the Windows folder dialog are not applicable.

## Interviews and saves

- Assign a unique expert/session code centrally (for example `EXP-001`); use codes, not names. One facilitator operates each interview. Parallel interviews are supported; concurrent editing of the **same interview** is not.
- **Save draft to Box folder** accepts incomplete work. **Finalize interview** blocks validation errors, requires confirmation, and requires a note explaining any remaining warnings/missing answers. Missing responses are never inferred.
- A final record locks the scientific inputs. To correct it, open its `session.json` on Start, resume as a draft, and record a revision reason. Previous files remain unchanged. Multiple finals are flagged by QC and require an explicit owner selection.
- A UUID is created once per interview and preserved on resume. Every JSON and every CSV schema contains session UUID, code, facilitator ID, interview date, app/instrument/schema versions, revision, save ID and status. Once saved, the code is bound to the UUID; choose **Start a new interview** for the next expert.
- Each save creates a new immutable revision directory:

```text
Interview_files/<code>_<full-session-uuid>/r0001_draft_<save-uuid>/
```

Each revision contains `session.json` (canonical record), 11 normalized CSV tables, `validation_report.txt`, and `COMPLETE.json` (a completion/checksum manifest). Incomplete writes are retained for diagnosis and excluded from QC pooling. Checksums detect incomplete sync or accidental changes; they are not a security/authentication mechanism.

The app confirms a **local write**, not cloud synchronization. Confirm that the revision is visible in Box online before closing out the interview. All facilitators need authorized access to the same study folder; local folder paths may differ. No central master CSV is edited during interviews.

## Recovery

- Every 30 seconds while a coded session is active, a new JSON snapshot is written and validated before it is committed. The last 10 snapshots per UUID are retained. Manual saves and session replacement also create recovery snapshots.
- The always-visible status strip shows the last successful local recovery save or its failure. It remains visible in screen-share mode, but does not display folder paths or expert names.
- Recovery files and computer settings are stored under `tools::R_user_dir("REALISE-Product-Workspace", "data")`, outside Box and the app code. The exact path is shown on Start. `REALISE_LOCAL_DIR` can specify another approved local recovery location.
- After a crash, relaunch, select a local recovery snapshot, and choose **Resume local snapshot**; alternatively upload `session.json` or a downloaded JSON. Restoration pauses saving until all fields have returned from the browser.
- Existing v0.3/schema 1.1.0 JSON files can be resumed. They receive a new UUID because none existed; original version metadata is retained as provenance. Import each legacy interview once; do not assign separate UUIDs by independently importing the same legacy file on multiple machines.
- The raw `workspace.inputs` snapshot retains inactive/hidden entries for recovery. Canonical `products` and CSVs exclude fields that are inapplicable to the current outcome or priority. Changes show a review warning. **Hide last product** retains that slot; **Add / restore next product** restores it. Review reused values before finalization.
- Local recovery is not an independent disaster backup. Verify Box upload; use institution-managed/encrypted computers and the project's approved access/retention rules. Delete study recovery data through an approved closeout process, not during collection.

## Weekly aggregation and QC — study owner

Run after the first 2–3 interviews, then weekly. Choose a new output folder each run:

```r
source("R/runtime.R")
require_study_runtime()
for (f in c("config.R", file.path("R", c("constants.R", "helpers.R", "lifecycle.R",
             "data_model.R", "export_helpers.R", "aggregation.R")))) source(f)
aggregate_interviews(
  root = "C:/your-local-Box-path/Interview_files",
  output = "C:/your-local-Box-path/QC/2026-10-01"
)
```

Or: `Rscript aggregate_interviews.R "Interview_files path" "new QC folder"`.

Outputs: `inventory.csv`, `qc_issues.csv`, `included_records.csv`, `QC_SUMMARY.txt`, and `master_*.csv` when eligible finals exist. QC checks completeness/checksums, versions, validation, draft-only sessions, identity conflicts, duplicate revisions, multiple finals and newer drafts. It never changes source interviews and never silently chooses between final records. A finalized interview with documented unanswered questions can be pooled, but its warnings remain visible in the QC report; final status is not a claim of scientific completeness.

For a reviewed correction with multiple finals, supply an owner-maintained CSV with columns `session_uuid,save_id` selecting the authoritative final; pass its filename as `selections_file`. Resolve code/UUID identity conflicts separately before pooling. Keep the selection register and QC reports with the study documentation. Load CSVs in R/Python or import text columns explicitly into Excel; do not execute formulas embedded in free-text responses.

## Ownership and release control

Isaac/study owner and one designated backup maintain the approved release ZIP, code register, QC reports and canonical-final selections. Changes during collection require a versioned release, regression tests and a brief change record. Keep the last approved release. No hosting, login system, database, REDCap integration or automatic cloud API access is introduced.

`instrument_version` identifies the instrument wording carried by this workspace; it is not a claim of IRB approval. Confirm that this version matches the study's approved instrument before deployment. Schema is 1.2.0; app is 0.4.0. `INSTRUMENT_MAPPING.md` describes the scientific fields; `CHANGELOG.md` describes this release.

## Verification

`validate_project.R` checks R syntax, the exact environment, data-model/export/recovery/QC tests, and creation of the Shiny app object. `tests/browser-smoke.cjs` is a developer-only browser workflow test (requires Node + Playwright; facilitators do not need them). See `VALIDATION.md` for executed checks and the remaining Windows/Box acceptance checklist.

Official environment references: [R Windows release](https://cran.r-project.org/bin/windows/base/), [renv restore](https://rstudio.github.io/renv/reference/restore.html). Exact versions are listed in `package-versions.csv` and `renv.lock`; R itself is installed separately.
