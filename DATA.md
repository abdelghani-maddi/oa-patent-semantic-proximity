# Data and reproduction requirements

The analytical data and numerical reference outputs are archived on Zenodo: https://doi.org/10.5281/zenodo.25523582 (version 1.0, CC BY-NC 4.0). Download `semantic_full_scored_pairs_rich.rds`, `semantic_scores_multi_body.csv`, `QSS_reference_outputs_and_documentation.zip` and `README.md`. No raw abstracts or full upstream corpus are redistributed. The documentation ZIP contains `SOURCE_RIGHTS.md`, `REPRODUCIBILITY.md`, the data dictionary, checksums and verification instructions. The exact historical source releases and extraction dates remain to be confirmed.

## Sources and inputs

The study links USPTO patent non-patent references (Marx & Fuegi / Reliance on Science) to OpenAlex works, uses the broad OpenAlex domains and OA classifications, and scores available patent and publication abstracts. Keep the original data vintage; current API results may differ.

| File / location | Role |
|---|---|
| `data/_pcs_oa.csv` | Citation records, patent identifiers, reference type, work IDs and citation position. Used for the full link data flow. |
| `data/patent_pub_similarity_specter2.csv` | Front-only scored links |
| `data/patent_pub_similarity_specter2_body.csv` | Body-only scored links |
| `data/id_patent_similarity.csv` | Both-position scored links |
| `data/front_domains.rds`, `body_domains.rds`, `both_domains.rds` | Position-specific work IDs, OA status and domain |
| `data/oa_baseline_domains.rds` | OpenAlex OA-by-domain baseline |
| `data/works_domains_long.rds` | Additional harmonized work-level domain information (when available) |
| `outputs_revision_qss/data_intermediate/openalex_rich_metadata_light.rds` | Frozen work-level enrichment: domain, subfield, publication year, FWCI, source, publisher, etc. The original metadata batches are an alternative. |
| `outputs_revision_qss/data_intermediate/scores_enriched_rich.rds` | Unfiltered enriched scores, including missing OA |
| `outputs_revision_qss/data_intermediate/semantic_full_scored_pairs_rich.rds` | Final analytical dataset used by the models (located during archival work) |
| Original abstract-pair inputs and validation pair file | Needed for score regeneration and the exact realized control sample |
| `outputs_semantic_validation/semantic_scores_multi_body.csv` | Historical validation score file used to calculate the validation tables |

The inventory detects column aliases and alternate names described in `00_config.R`. Use a single input directory and explicit paths instead of relying on historical output folders.

## Source licenses and attribution

- Reliance on Science (Marx & Fuegi): CC BY-NC 4.0 (https://relianceonscience.org/). The archived linkages derive from this resource; the exact historical input release and checksum remain to be recovered.
- OpenAlex metadata: CC0 (https://docs.openalex.org/). Third-party text rights are separate; no raw abstracts are redistributed.
- PatentsView: source of patent metadata/abstracts (https://patentsview.org/); raw abstract text is not included in the deposit.

The deposit's CC BY-NC 4.0 license covers the shared analytical data and reference outputs without extending the software's MIT license to data or overriding upstream rights.

## Core variables

| Variable | Meaning |
|---|---|
| `patent_id` | Harmonized US patent identifier |
| `work_id` / `oaid` | OpenAlex work identifier |
| `dataset` | Front, Body, Both (mutually exclusive citation position) |
| `oa_status` | closed, bronze, green, hybrid, gold, diamond |
| `domain_name`, `subfield_name` | OpenAlex topic classification |
| `publication_year` | Publication year used for fixed effects |
| `fwci` | Field-weighted citation impact; missingness modeled explicitly |
| `source_display_name`, `publisher` | Source and publisher fixed-effect variables |
| `similarity` / `semantic_similarity` | SPECTER2 cosine score |
| `patent_abstract`, `pub_abstract` | Text input columns for the Python scripts |
| `validation_pair_id`, `control_type` | Validation pair identity and cited/random/matched label |

## Reference counts

| Citation position | All distinct links | Scored links | Scored with known OA |
|---|---:|---:|---:|
| Front | 19,882,137 | 50,880 | 50,880 |
| Body | 9,616,412 | 205,760 | 205,760 |
| Both | 3,198,028 | 2,015,804 | 2,014,629 |
| Total | 32,696,577 | 2,272,444 | 2,271,269 |

The coverage rates differ strongly by position, and the scored sample is not a uniform sample of all citation links. Global upper-tail thresholds are approximately 0.928 and 0.942; precise archived values are in `reference_outputs/tail_thresholds.csv`. The validation sample and OA-usable analytical sample are distinct.

## Outstanding archive tasks

- Identify and freeze the original citation and OpenAlex source releases/extraction dates, exact upstream extraction and join scripts, original patent–publication abstract-pair files and validation pairs/scores.
- The script originally named 04_build_semantic_inputs.R was a placeholder, not the code that assembled these pairs. The gap cannot be filled by inventing the upstream steps.
- Retrieve the unfiltered rich scores, metadata snapshot and input tables; the filtered analytical RDS is available on Zenodo.
- Confirm the exact original data releases and their reuse terms against the frozen input files, if recovered. The deposit contains identifiers, metadata and scores, not full abstract text.
- The analytical data and checksum manifest are deposited on Zenodo; incorporate recovered upstream inputs and precise release dates if permitted.
- Record R/Python environments, exact model versions and the results of a complete rerun.
