# Initiation file

## Package upload
if (TRUE) {rm(list = ls() )}
if (TRUE) {
  suppressWarnings(suppressMessages({
    ### PASSWORD
    library(rstudioapi)
    ### DATA: obtain, wrangle and explore
    library(RJDBC)
    library(readxl)
    library(jsonlite)
    library(tidyverse)
    library(lubridate)
    library(stringi)
    library(janitor)
    ### TABLES: create and modify
    library(gtsummary)
    library(flextable)
    library(kableExtra)
    library(sjPlot)
    ### PLOTS
    library(ggpubr)
    library(cowplot)
    library(ggdist)
    library(ggbeeswarm)
    ### STATS
    library(glmmTMB)
    library(rms)
    library(rmsb)
    library(brms)
    library(emmeans)
    library(car)
    library(nlme)
    library(arm)
    library(pROC)
  }))
}

path <- '/home/ticf/secured_data/GitRepo/ticf/950_LUCE_RAS_alternative_arm'
setwd(path)

seeding <- 2026

## Functions

### set functions clashes
select <- dplyr::select
rename <- dplyr::rename
mutate <- dplyr::mutate
recode <- dplyr::recode
summarise <- dplyr::summarise
count <- dplyr::count

### loading custom functions
invisible(
  lapply(
    list.files(
      'r/functions', pattern = "\\.R$", full.names = TRUE), 
    source)
)


## Create folders
folders <- c("data", 
             "data/db_history", 
             "gitignore",
             "gitignore/run",
             "gitignore/figures",
             "gitignore/data",
             "gitignore/html_reports")

invisible(
  lapply(
    folders, function(x) if (!dir.exists(x)) 
      dir.create(x, recursive = TRUE)
  )
)


## Set seed
set.seed(seeding)

## Group labels and colours

### In R, genotypes are named han_sd, tgr, tg7371 and tgr_tg7371, and the
### surgery is sham or nx_acf (5/6 renal mass reduction on day 0 followed
### by aortocaval fistula on day +14). The investigator's full labels are
### used only as text in figures
group_labels <- c(
  "sham_han_sd" = "HanSD",
  "sham_tgr" = "TGR",
  "sham_tg7371" = "TG7371",
  "sham_tgr_tg7371" = "TGR/TG7371",
  "nx_acf_han_sd" = "5/6 NX + ACF HanSD",
  "nx_acf_tgr" = "5/6 NX + ACF TGR",
  "nx_acf_tg7371" = "5/6 NX + ACF TG7371",
  "nx_acf_tgr_tg7371" = "5/6 NX + ACF TGR/TG7371"
)

### colours close to the investigator's figures: sham-operated groups in
### blue, red, violet and pink, 5/6 NX + ACF groups in green, orange,
### turquoise and brown (AI choice, not approved yet)
### the colours of the investigator's own figures, read from them
group_colors <- c(
  "sham_han_sd" = "#0000FF",
  "sham_tgr" = "#FF0000",
  "sham_tg7371" = "#AD07E3",
  "sham_tgr_tg7371" = "#F71480",
  "nx_acf_han_sd" = "#00C000",
  "nx_acf_tgr" = "#FF6000",
  "nx_acf_tg7371" = "#A00000",
  "nx_acf_tgr_tg7371" = "#94641F"
)


## Data

### The raw data are in the GraphPad Prism file of the investigator
### (gitignore/data, see the project CLAUDE.md). A .prism file is a zip
### archive: every data table is stored as a csv file with one column per
### experimental group, and the column titles are stored as json files

prism_file <- paste0(
  "gitignore/data/",
  "for Journal of Hypertension - last version.prism"
)

### one file inside the Prism archive, read as json
read_prism_json <- function(file_in_zip) {
  fromJSON(unz(prism_file, file_in_zip))
}

if (!file.exists("data/data_950.rds")) {

  prism_files <- unzip(prism_file, list = TRUE)$Name

  ### titles of all data columns (one json file per column)
  column_titles <- purrr::map_dfr(
    prism_files[str_detect(prism_files, "^data/sets/.*json$")],
    function(file_in_zip) {
      column <- read_prism_json(file_in_zip)

      ### a few titles carry formatting and are stored as a list, and
      ### empty columns of the Prism file have no title at all
      title <- column$title
      if (is.list(title)) title <- title$string
      if (is.null(title)) title <- NA_character_

      data.frame(
        uid = column$uid,
        title = as.character(title)
      )
    }
  )

  ### every data table of the Prism file: its title, the csv file with the
  ### values and the titles of its columns
  prism_tables <- purrr::map(
    prism_files[str_detect(prism_files, "^data/sheets/.*sheet.json$")],
    read_prism_json
  )

  ### values of one data table, as one row per animal and column
  read_prism_table <- function(sheet) {
    values <- read.csv(
      unz(prism_file, paste0("data/tables/", sheet$table$uid, "/data.csv")),
      header = FALSE
    )

    titles <- column_titles$title[
      match(sheet$table$dataSets, column_titles$uid)
    ]

    ### one column of the table at a time, because the two columns of the
    ### heart failure score of the same group have the same title
    purrr::map_dfr(
      seq_along(values),
      function(column_nr) {
        data.frame(
          column_title = titles[column_nr],
          column_nr = column_nr,
          value = values[[column_nr]]
        ) |>
          dplyr::filter(!is.na(value)) |>
          dplyr::mutate(animal_nr = dplyr::row_number())
      }
    ) |>
      ### 'mezera' is an empty column that only makes a gap in the graphs
      dplyr::filter(
        !is.na(column_title),
        column_title != "mezera"
      ) |>
      data.frame()
  }

  ### the Prism file contains an older, incomplete copy of two tables, so
  ### from tables with the same title we take the one with more values
  read_prism_variable <- function(sheet_title) {
    sheets <- purrr::keep(
      prism_tables,
      ~ identical(.x$title, sheet_title)
    )

    tables <- purrr::map(sheets, read_prism_table)

    tables[[which.max(purrr::map_int(tables, nrow))]]
  }

  ### all variables except the heart failure score, which has two columns
  ### per group (day +12 and day +19) and is read separately below
  variables <- c(
    "sbp" = "Systolic Blood Pressure",
    "plasma_ang17" = "plasma ANG 1-7",
    "plasma_ang2" = "plasma ANG II",
    "plasma_ratio" = "plasma ANG 1-7 vs. ANG II",
    "kidney_ang17" = "kidney ANG 1-7",
    "kidney_ang2" = "kidney ANG II",
    "kidney_ratio" = "kidney ANG 1-7 vs. ANG II",
    "lvw_tibia" = "LVW to tibia lenght",
    "rvw_tibia" = "RVW to tibia lenght",
    "rvw_lvw" = "RVW to LVW",
    "hw_tibia" = "Whole Heart Weight to Tibial Lenght"
  )

  measurements <- purrr::imap_dfr(
    variables,
    function(sheet_title, variable) {
      read_prism_variable(sheet_title) |>
        dplyr::mutate(variable = variable)
    }
  )

  ### in the whole heart weight table the last value of every column is
  ### the mean of the animals above it, not another animal: it equals that
  ### mean in all sixteen columns, which is why that table had one animal
  ### more than LVW and RVW in every group. It is dropped here
  measurements <- measurements |>
    dplyr::group_by(variable, column_title) |>
    dplyr::filter(variable != "hw_tibia" | animal_nr < max(animal_nr)) |>
    dplyr::ungroup() |>
    data.frame()

  ### heart failure score: the first four columns of the table are day +12
  ### (after 5/6 NX alone) and the next four are day +19 (5 days after ACF
  ### creation); the same animals are measured on both days, so the animal
  ### number links them. Only 5/6 NX + ACF animals were scored
  read_hf_score <- function(sheet_title) {
    scores <- read_prism_variable(sheet_title)

    scores |>
      dplyr::mutate(
        variable = dplyr::if_else(
          dplyr::row_number() <= nrow(scores) / 2,
          "hf_score_d12",
          "hf_score_d19"
        )
      )
  }

  hf_scores <- dplyr::bind_rows(
    read_hf_score("HF score - male"),
    read_hf_score("HF score - female")
  )

  ### final table: one row per animal and measured variable. Animals are
  ### not linked between variables: the Prism file has no animal
  ### identifier and the group sizes differ between variables. Within the
  ### plasma and the kidney tables the animal number does link the values
  ### (the ANG 1-7 to ANG II ratio of each row equals ANG 1-7 / ANG II),
  ### and it links the two days of the heart failure score
  data_950 <- dplyr::bind_rows(
    measurements,
    hf_scores
  ) |>
    dplyr::mutate(
      sex = dplyr::if_else(
        str_detect(column_title, "\u2640"),
        "female",
        "male"
      ),
      surgery = dplyr::if_else(
        str_detect(column_title, "^5/6NX \\+ ACF"),
        "nx_acf",
        "sham"
      ),
      genotype_label = column_title |>
        str_remove("^5/6NX \\+ ACF ") |>
        str_remove(" \\+ [\u2640\u2642]$"),
      genotype = dplyr::case_when(
        genotype_label == "HanSD" ~ "han_sd",
        genotype_label == "TGR" ~ "tgr",
        genotype_label == "TG7371" ~ "tg7371",
        genotype_label == "TGR/TG7371" ~ "tgr_tg7371"
      ),
      group = paste0(surgery, "_", genotype),
      animal_id = paste0(
        group,
        "_",
        str_sub(sex, 1, 1),
        "_",
        str_pad(animal_nr, width = 2, pad = "0")
      ),
      sex = factor(sex, levels = c("male", "female")),
      genotype = factor(
        genotype,
        levels = c("han_sd", "tgr", "tg7371", "tgr_tg7371")
      ),
      surgery = factor(surgery, levels = c("sham", "nx_acf")),
      group = factor(group, levels = names(group_labels))
    ) |>
    dplyr::select(
      animal_id,
      sex,
      genotype,
      surgery,
      group,
      variable,
      value
    ) |>
    dplyr::arrange(
      variable,
      sex,
      group,
      animal_id
    ) |>
    data.frame()

  saveRDS(data_950, "data/data_950.rds")
}

data_950 <- readRDS("data/data_950.rds")
