# Code provenance and scope

The repository reorganizes the recovered analysis scripts for the accepted manuscript; it is not a byte-for-byte export of the original working directory. File paths and comments have been standardized, obsolete alternatives removed, and specific execution issues repaired. The original source archives are retained outside this release; the cleanup is not an authorship or AI-use certification. The published results are the comparison target, not a result of changing the statistical specifications.

- `00_config.R` comes from the author-supplied configuration (QSS revision workflow).
- `R/` contains the retained shared cleaning, IO, sampling and similarity functions.
- `scripts/` retains the selected scientific scripts from the author-supplied archive, including the final September script.
- `scripts/render_figures.R` consolidates the published plotting portions of `24c_rebuild_figures_1_4.R`, `13_reproduce_submitted_figures_revised.R`, `19_paper_ready_tables_figures.R` and `24_submission_gap_outputs.R`. Only paths, file names and export resolution have been standardized. The numerical plotting inputs are unchanged.
- `python/` consolidates the main SPECTER2 scoring script and the semantic-validation scripts. The original clean-text, sampling, random-number seeds, vectorization, model IDs and similarity definitions are retained; input/output arguments and cache validation replace machine-specific settings.
- `reference_outputs/` contains one copy of each required aggregate or diagnostic, relabeled with the accepted article numbering.

## Technical changes

- All input files are resolved via a designated data directory. Private paths and old-folder scanning were removed.
- The sampling wrapper called an undefined function in the recovered script; it now calls the existing `stratified_samples_replicated` helper.
- The metadata-fetch resume code now identifies already-downloaded records by `work_id`, the ID field the script writes. The API key and email remain environment variables; no local credentials or email are stored.
- Validation score reuse checks the entire input file and pair identity; partial columns are recomputed. It no longer relies solely on row count.
- Shared model and OpenAlex functions from the older helper archive are omitted because the final scripts implement these operations directly.
- Coverage and final models require the explicitly named rich datasets and the full-link counts. No fallback to a filtered or less complete dataset is permitted.
- Output write failures are explicit rather than creating timestamped copies. The corrected aggregation definitions and full-sample M0–M4 specifications are retained.

## Excluded historical scripts

The following files are not separate release scripts because they are earlier, duplicate, editorial, or incomplete. Retain the original archive privately for provenance. Their omission is not a deletion of the original files.

| Recovered script | Reason |
|---|---|
| `00_install_required_packages.R` | Superseded by documented workflow and dependency installer. |
| `00_run_all.R` | Superseded by documented workflow and dependency installer. |
| `02_build_uspto_scope.R` | Earlier/alternate exploratory analysis or compatibility script; final analyses use retained scripts. |
| `03_build_openalex_metadata.R` | Earlier/alternate exploratory analysis or compatibility script; final analyses use retained scripts. |
| `04_build_semantic_inputs.R` | Template placeholder; no executable analysis. |
| `07_alignment_H2_H3.R` | Earlier/alternate exploratory analysis or compatibility script; final analyses use retained scripts. |
| `08_robustness.R` | Template placeholder; no executable analysis. |
| `08_validate_similarity.R` | Earlier/alternate exploratory analysis or compatibility script; final analyses use retained scripts. |
| `09_H2_H3_descriptive.R` | Earlier/alternate exploratory analysis or compatibility script; final analyses use retained scripts. |
| `09_export_tables_figures.R` | Template placeholder; no executable analysis. |
| `09_make_paper_tables.R` | Manuscript preparation or historical editorial/consistency workflow; not needed to estimate final results. |
| `10_make_paper_figures.R` | Earlier/alternate exploratory analysis or compatibility script; final analyses use retained scripts. |
| `10_models.R` | Earlier/alternate exploratory analysis or compatibility script; final analyses use retained scripts. |
| `11_reviewer_robustness_tables.R` | Earlier/alternate exploratory analysis or compatibility script; final analyses use retained scripts. |
| `11_robustness.R` | Earlier/alternate exploratory analysis or compatibility script; final analyses use retained scripts. |
| `12_make_response_matrix.R` | Manuscript preparation or historical editorial/consistency workflow; not needed to estimate final results. |
| `12_response_outputs.R` | Manuscript preparation or historical editorial/consistency workflow; not needed to estimate final results. |
| `13_reproduce_submitted_figures_revised.R` | Relevant accepted-figure code consolidated in render_figures.R; earlier figure numbering not retained. |
| `17_write_revision_text_snippets.R` | Manuscript preparation or historical editorial/consistency workflow; not needed to estimate final results. |
| `19_paper_ready_tables_figures.R` | Relevant accepted-figure code consolidated in render_figures.R; earlier figure numbering not retained. |
| `20_polish_paper_figures.R` | Earlier figure variant, including a self-modifying local export patch; not needed for accepted figures. |
| `21_clean_word_tables_for_reviewers.R` | Manuscript preparation or historical editorial/consistency workflow; not needed to estimate final results. |
| `22_consistency_audit_before_submission.R` | Manuscript preparation or historical editorial/consistency workflow; not needed to estimate final results. |
| `23_output_locator_and_manuscript_pack.R` | Manuscript preparation or historical editorial/consistency workflow; not needed to estimate final results. |
| `24c_rebuild_figures_1_4.R` | Relevant accepted-figure code consolidated in render_figures.R; earlier figure numbering not retained. |
| `99_run_remaining_pipeline.R` | Superseded by documented workflow and dependency installer. |
| `patch_v13_safe_write_and_labels.R` | Historical patch; not run as an independent analysis. |
| `read_scores_revised_patch_v12.R` | Historical patch; not run as an independent analysis. |

The separate exploratory R notebook and Python commented/interactive alternatives were not retained as additional executable releases. The original main-text abstract-pair assembly script remains missing (the recovered R file is only a template).
