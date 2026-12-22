# 00_config.R — QSS revision workflow

suppressPackageStartupMessages({
  library(tidyverse)
  library(fs)
  library(glue)
})

# 1. Main paths

CODE_ROOT <- normalizePath(Sys.getenv("QSS_CODE_ROOT", unset = getwd()), winslash = "/", mustWork = TRUE)
if (!file.exists(file.path(CODE_ROOT, "00_config.R"))) stop("Run from the repository root or set QSS_CODE_ROOT.")

DATA_ROOT <- Sys.getenv("QSS_DATA_ROOT", unset = file.path(CODE_ROOT, "data"))
DATA_ROOT <- normalizePath(DATA_ROOT, winslash = "/", mustWork = FALSE)

OUTPUT_ROOT <- file.path(CODE_ROOT, "outputs_revision_qss")
DIR_CHECKS  <- file.path(OUTPUT_ROOT, "checks")
DIR_INTER   <- file.path(OUTPUT_ROOT, "data_intermediate")
DIR_TABLES  <- file.path(OUTPUT_ROOT, "tables")
DIR_FIGURES <- file.path(OUTPUT_ROOT, "figures")
DIR_LOGS    <- file.path(OUTPUT_ROOT, "logs")

invisible(dir_create(c(
  OUTPUT_ROOT, DIR_CHECKS, DIR_INTER, DIR_TABLES, DIR_FIGURES, DIR_LOGS
)))

# 2. Manual overrides

# to the most important files. If a file does not exist, the inventory
# script will report it.

FILE_MANUAL_OVERRIDES <- list(
  npr_raw = file.path(DATA_ROOT, "_pcs_oa.csv"),
  
  # Semantic scores
  scores_front = file.path(DATA_ROOT, "patent_pub_similarity_specter2.csv"),
  scores_body  = file.path(DATA_ROOT, "patent_pub_similarity_specter2_body.csv"),
  scores_both  = file.path(DATA_ROOT, "id_patent_similarity.csv"),
  
  # OpenAlex / domain objects
  works_domains_long  = file.path(DATA_ROOT, "works_domains_long.rds"),
  oa_baseline_domains = file.path(DATA_ROOT, "oa_baseline_domains.rds"),
  front_domains       = file.path(DATA_ROOT, "front_domains.rds"),
  body_domains        = file.path(DATA_ROOT, "body_domains.rds"),
  both_domains        = file.path(DATA_ROOT, "both_domains.rds"),
  
  # Patent abstracts
  patent_abstracts = file.path(DATA_ROOT, "pub_patents_abstract_front.rds")
)

# 3. Known paths

# This avoids accidentally using outdated files.

FILE_AUTO_KNOWN_PATHS <- list(
  scores_front = c(
    file.path(DATA_ROOT, "patent_pub_similarity_specter2.csv")
  ),
  scores_body = c(
    file.path(DATA_ROOT, "patent_pub_similarity_specter2_body.csv")
  ),
  scores_both = c(
    file.path(DATA_ROOT, "id_patent_similarity.csv"),
    file.path(DATA_ROOT, "patent_pub_similarity_specter2_both.csv")
  )
)

# 4. Search roots

SEARCH_ROOTS <- DATA_ROOT

SEARCH_ROOTS <- normalizePath(SEARCH_ROOTS, winslash = "/", mustWork = FALSE)
SEARCH_ROOTS <- SEARCH_ROOTS[dir_exists(SEARCH_ROOTS)]

# 5. Filename patterns

FILE_PATTERNS <- list(
  # Raw NPR file
  npr_raw = c(
    "(^|/|\\\\)_pcs_oa\\.csv$",
    "pcs.*oa.*\\.csv$"
  ),
  
  # Semantic scores
  scores_front = c(
    "patent_pub_similarity_specter2\\.csv$",
    "front.*similarity.*\\.csv$",
    "similarity.*front.*\\.csv$"
  ),
  scores_body = c(
    "patent_pub_similarity_specter2_body\\.csv$",
    "body.*similarity.*\\.csv$",
    "similarity.*body.*\\.csv$",
    "body.*specter.*\\.csv$"
  ),
  scores_both = c(
    "id_patent_similarity\\.csv$",
    "patent_pub_similarity_specter2_both\\.csv$",
    "both.*similarity.*\\.csv$",
    "similarity.*both.*\\.csv$",
    "both.*specter.*\\.csv$"
  ),
  
  # OpenAlex matched objects
  oax_front = c(
    "OpenAlex_de_front\\.rds$",
    "oax.*front.*\\.rds$",
    "openalex.*front.*\\.rds$"
  ),
  oax_body = c(
    "OpenAlex_de_merge3_1\\.rds$",
    "oax.*body.*\\.rds$",
    "openalex.*body.*\\.rds$",
    "de_merge3.*\\.rds$"
  ),
  oax_both = c(
    "oax_works_both_new\\.rds$",
    "oax.*both.*\\.rds$",
    "openalex.*both.*\\.rds$"
  ),
  oax_all = c(
    "npr_body_us_oax_all\\.rds$",
    "df_oax_npr_body_us\\.rds$"
  ),
  
  # OpenAlex baseline and domain files
  oa_baseline_domains = c(
    "oa_baseline_domains\\.rds$"
  ),
  works_domains_long = c(
    "works_domains_long\\.rds$",
    "works_domains_long_new\\.rds$",
    "works_domains_long.*\\.rds$"
  ),
  front_domains = c(
    "front_domains\\.rds$"
  ),
  body_domains = c(
    "body_domains\\.rds$"
  ),
  both_domains = c(
    "both_domains\\.rds$"
  ),
  
  # PatentsView / auxiliary files
  patent_abstracts = c(
    "pub_patents_abstract.*\\.rds$",
    "patent.*abstract.*\\.(rds|csv|tsv)(\\.gz)?$"
  ),
  inventor = c(
    "g_inventor_disambiguated.*\\.tsv(\\.gz)?$"
  ),
  assignee = c(
    "g_assignee_disambiguated.*\\.tsv(\\.gz)?$"
  ),
  location = c(
    "g_location_disambiguated.*\\.tsv(\\.gz)?$"
  ),
  patent_family = c(
    ".*family.*\\.(rds|csv|tsv)(\\.gz)?$",
    "docdb.*\\.(rds|csv|tsv)(\\.gz)?$"
  )
)

# 6. Analytical constants

OA_LEVELS <- c("closed", "bronze", "green", "hybrid", "gold", "diamond")
DATASET_LEVELS <- c("Front", "Body", "Both")

N_SAMPLE_PER_POSITION <- 50000
N_SAMPLE_REPLICATES <- 10
SEED <- 123
