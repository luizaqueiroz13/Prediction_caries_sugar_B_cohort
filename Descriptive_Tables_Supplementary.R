# ============================================================
# DESCRIPTIVE TABLES BY OUTCOME: ECC AND SSB
# ============================================================
# This script generates descriptive tables for participants
# with observed values of each outcome:
#   1. Early childhood caries (ECC)
#   2. Early sugar-sweetened beverage consumption (SSB)
#
# Continuous variables are summarized as mean (SD).
# Categorical variables are summarized as n (%).
# Missing values are not displayed in the tables.
#
# IMPORTANT:
# Run the relevant preprocessing scripts first so that the
# objects `dados_filtrados` (ECC) and `dados_dummy` (SSB)
# are available in the R environment.
# ============================================================


# -------------------- Load required packages -------------------- #

library(dplyr)
library(gtsummary)
library(flextable)


# -------------------- Define variable groups -------------------- #

# Continuous variables used in both descriptive tables.
vars_numericas <- c(
  "pessoasp",
  "comodos",
  "rendafp",
  "idademae",
  "peso",
  "N_totaldedentes",
  "IDADEC",
  "zscore",
  "PRESG"
)

# Categorical variables used in the ECC descriptive table.
vars_categoricas_ecc <- c(
  "moracompp",
  "dormitor",
  "ativremp",
  "Classe",
  "aguabeber_new",
  "chefep_new",
  "tiparto",
  "pss_categoria",
  "moss_categoria",
  "reve_categoria",
  "blockupf2",
  "choc_soda",
  "maepufa_new",
  "sbucal",
  "gengiva",
  "dente",
  "perioeke_dic",
  "periodontitis",
  "cesareo",
  "cariemae",
  "ecc",
  "IPV15"
)

# Categorical variables used in the SSB descriptive table.
# ECC is not included as an outcome in this table.
vars_categoricas_ssb <- c(
  "moracompp",
  "dormitor",
  "ativremp",
  "Classe",
  "aguabeber",
  "chefep_new",
  "tiparto",
  "pss_categoria",
  "moss_categoria",
  "reve_categoria",
  "blockupf2",
  "choc_soda",
  "maepufa_new",
  "sbucal",
  "gengiva",
  "dente",
  "perioeke_dic",
  "periodontitis",
  "cesareo",
  "cariemae",
  "SSBcriasemana",
  "IPV15"
)


# -------------------- Define descriptive labels -------------------- #

# Labels for variables included in the ECC and SSB tables.
variable_labels <- list(
  pessoasp ~ "People at home",
  moracompp ~ "Live with children",
  comodos ~ "Rooms",
  dormitor ~ "Bedrooms",
  ativremp ~ "Remunerated activity (mother)",
  rendafp ~ "Family income (in 2010)",
  Classe ~ "Economic class",
  aguabeber_new ~ "Drinking water source",
  aguabeber ~ "Drinking water source",
  chefep_new ~ "Head of family",
  idademae ~ "Age (mother)",
  peso ~ "Weight (mother)",
  tiparto ~ "Type of delivery",
  pss_categoria ~ "Perceived stress scale",
  moss_categoria ~ "Medical Outcomes Study (MOS)",
  reve_categoria ~ "Report of stressful life events",
  blockupf2 ~ "Consumption of ultra-processed foods during pregnancy",
  choc_soda ~ "Consumption of sugary drinks during pregnancy",
  maepufa_new ~ "PUFA index (mother)",
  sbucal ~ "Self-perception of oral health before pregnancy",
  gengiva ~ "Gum changes during pregnancy (self-perception)",
  dente ~ "Dental status (mother)",
  N_totaldedentes ~ "Total number of teeth (mother)",
  perioeke_dic ~ "Periodontitis (mother)",
  periodontitis ~ "Periodontitis",
  cesareo ~ "Cesarean delivery",
  cariemae ~ "Dental caries (mother)",
  IDADEC ~ "Age in months (children)",
  zscore ~ "BMI z-score (children)",
  PRESG ~ "Gingival bleeding index (children)",
  IPV15 ~ "Visible plaque (above 15%) (children)",
  ecc ~ "Dental caries (children)",
  SSBcriasemana ~ "Early sugar consumption (children)"
)


# -------------------- Define a reusable table function -------------------- #

# This function:
#   1. Checks which requested variables are available.
#   2. Converts continuous variables to numeric.
#   3. Converts categorical variables to factors.
#   4. Generates a descriptive table using gtsummary.
#   5. Applies labels and formatting.
#
# Variables not found in the dataset are reported and omitted.
# This prevents the script from stopping because of a variable
# that is not present in a particular outcome-specific dataset.

create_descriptive_table <- function(data,
                                     outcome,
                                     numeric_vars,
                                     categorical_vars,
                                     table_caption) {

  # Keep participants with an observed outcome.
  if (!outcome %in% names(data)) {
    stop("The outcome variable '", outcome, "' was not found.")
  }

  data_outcome <- data %>%
    filter(!is.na(.data[[outcome]]))

  cat("\nOutcome:", outcome, "\n")
  cat("Number of participants with observed outcome:",
      nrow(data_outcome), "\n")
  cat("\nOutcome distribution:\n")
  print(table(data_outcome[[outcome]], useNA = "always"))

  # Identify variables available in the dataset.
  numeric_available <- intersect(numeric_vars, names(data_outcome))
  categorical_available <- intersect(
    categorical_vars,
    names(data_outcome)
  )

  # Report variables that were requested but not found.
  missing_numeric <- setdiff(numeric_vars, names(data_outcome))
  missing_categorical <- setdiff(
    categorical_vars,
    names(data_outcome)
  )

  if (length(missing_numeric) > 0) {
    message(
      "Numeric variables not found and omitted: ",
      paste(missing_numeric, collapse = ", ")
    )
  }

  if (length(missing_categorical) > 0) {
    message(
      "Categorical variables not found and omitted: ",
      paste(missing_categorical, collapse = ", ")
    )
  }

  # Remove the outcome from the numeric list if it was included there.
  numeric_available <- setdiff(numeric_available, outcome)

  # Ensure that the outcome is included among categorical variables.
  if (outcome %in% names(data_outcome) &&
      !outcome %in% categorical_available) {
    categorical_available <- c(categorical_available, outcome)
  }

  # Convert variables to their intended data types.
  data_outcome <- data_outcome %>%
    mutate(
      across(
        all_of(numeric_available),
        ~ suppressWarnings(as.numeric(as.character(.)))
      ),
      across(
        all_of(categorical_available),
        as.factor
      )
    )

  # Select variables for the descriptive table.
  variables_for_table <- unique(c(
    numeric_available,
    categorical_available
  ))

  if (length(variables_for_table) == 0) {
    stop("No variables are available to generate the descriptive table.")
  }

  # Keep only labels corresponding to variables in this table.
  labels_available <- variable_labels[
    names(variable_labels) %in% variables_for_table
  ]

  # Generate the descriptive table.
  descriptive_table <- data_outcome %>%
    select(all_of(variables_for_table)) %>%
    tbl_summary(
      type = list(
        all_of(numeric_available) ~ "continuous",
        all_of(categorical_available) ~ "categorical"
      ),
      statistic = list(
        all_continuous() ~ "{mean} ({sd})",
        all_categorical() ~ "{n} ({p}%)"
      ),
      digits = list(
        all_continuous() ~ 2,
        all_categorical() ~ c(0, 1)
      ),
      missing = "no",
      label = labels_available
    ) %>%
    modify_header(
      label = "**Characteristic**",
      all_stat_cols() ~ "**N = {N}**"
    ) %>%
    modify_caption(table_caption) %>%
    bold_labels()

  list(
    data = data_outcome,
    table = descriptive_table,
    n = nrow(data_outcome),
    variables = variables_for_table
  )
}


# ============================================================
# TABLE 1. DESCRIPTIVE CHARACTERISTICS BY ECC OUTCOME
# ============================================================


# -------------------- Prepare the ECC analytic sample -------------------- #

# Keep participants with observed ECC data.
# The source dataset for this analysis is `dados_filtrados`.

if (!exists("dados_filtrados")) {
  stop(
    "The object 'dados_filtrados' was not found. ",
    "Run the ECC preprocessing script first."
  )
}

ecc_results <- create_descriptive_table(
  data = dados_filtrados,
  outcome = "ecc",
  numeric_vars = vars_numericas,
  categorical_vars = vars_categoricas_ecc,
  table_caption = paste0(
    "**Table 1. Descriptive characteristics of participants ",
    "with observed ECC data.**"
  )
)

# -------------------- Display the ECC descriptive table -------------------- #

tabela1_ecc <- ecc_results$table

cat("\nECC analytic sample size:", ecc_results$n, "\n")
print(tabela1_ecc)

# -------------------- Export the ECC table to Word -------------------- #

tabela1_ecc %>%
  as_flex_table() %>%
  save_as_docx(
    path = "Table1_ECC_Descriptive.docx"
  )


# ============================================================
# SUPPLEMENTARY TABLE S2. DESCRIPTIVE CHARACTERISTICS BY SSB OUTCOME
# ============================================================


# -------------------- Prepare the SSB analytic sample -------------------- #

# Keep participants with observed SSB outcome data.
# The source dataset for this analysis is `dados_dummy`.

if (!exists("dados_dummy")) {
  stop(
    "The object 'dados_dummy' was not found. ",
    "Run the SSB preprocessing script first."
  )
}

ssb_results <- create_descriptive_table(
  data = dados_dummy,
  outcome = "SSBcriasemana",
  numeric_vars = vars_numericas,
  categorical_vars = vars_categoricas_ssb,
  table_caption = paste0(
    "**Supplementary Table S2. Descriptive characteristics ",
    "of participants with observed early sugar consumption data.**"
  )
)

# -------------------- Display the SSB descriptive table -------------------- #

tabela1_ssb <- ssb_results$table

cat("\nSSB analytic sample size:", ssb_results$n, "\n")
print(tabela1_ssb)

# -------------------- Export the SSB table to Word -------------------- #

tabela1_ssb %>%
  as_flex_table() %>%
  save_as_docx(
    path = "Table_S2_SSB_Descriptive.docx"
  )


# -------------------- Final sample size summary -------------------- #

sample_size_summary <- data.frame(
  Outcome = c("ECC", "SSB"),
  Participants_with_observed_outcome = c(
    ecc_results$n,
    ssb_results$n
  )
)

cat("\nFinal sample sizes used for the descriptive tables:\n")
print(sample_size_summary)

write.csv(
  sample_size_summary,
  "Descriptive_Tables_Sample_Sizes.csv",
  row.names = FALSE
)


# =========================================================
# BASE DATASET FOR COMPARISON OF FOLLOW-UP LOSSES - SSB
# =========================================================

# Create groups according to the availability of the SSB outcome
dados_perdas_SSB <- dados %>%
  mutate(
    grupo_SSB = ifelse(
      is.na(SSBcriasemana),
      "Sem dados do desfecho",
      "Com dados do desfecho"
    ),
    grupo_SSB = factor(
      grupo_SSB,
      levels = c(
        "Com dados do desfecho",
        "Sem dados do desfecho"
      )
    )
  )


# -------------------- Recode Baseline Variables -------------------- #

# Recode household head
dados_perdas_SSB <- dados_perdas_SSB %>%
  mutate(
    chefep_new = case_when(
      chefep == 1 ~ 1,       # Mother is the head
      chefep == 2 ~ 2,       # Partner is the head
      !is.na(chefep) ~ 3,    # Other
      TRUE ~ NA_real_
    ),
    chefep_new = factor(
      chefep_new,
      levels = c(1, 2, 3),
      labels = c(
        "Mother",
        "Partner",
        "Other"
      )
    )
  )


# Recode drinking water source
dados_perdas_SSB <- dados_perdas_SSB %>%
  mutate(
    aguabeber_new = case_when(
      aguabeber == 1 ~ "1",
      aguabeber == 2 ~ "2",
      aguabeber %in% c(3, 5) ~ "3",
      TRUE ~ NA_character_
    ),
    aguabeber_new = factor(
      aguabeber_new,
      levels = c("1", "2", "3"),
      labels = c(
        "Category 1",
        "Category 2",
        "Category 3"
      )
    )
  )


# -------------------- Check Sample Size -------------------- #

# Check total sample size and distribution across groups
nrow(dados_perdas_SSB)

table(
  dados_perdas_SSB$grupo_SSB,
  useNA = "ifany"
)


# =========================================================
# SELECTED BASELINE VARIABLES
# =========================================================

# Continuous variables
vars_numericas_SSB <- c(
  "pessoasp",
  "comodos",
  "rendafp",
  "peso",
  "pgordura"
)

# Categorical variables
vars_categoricas_SSB <- c(
  "morafilhop",
  "dormitor",
  "ativremp",
  "aguabeber_new",
  "chefep_new",
  "sbucal",
  "gengiva"
)

# Combine selected variables
variaveis_selecionadas <- c(
  vars_numericas_SSB,
  vars_categoricas_SSB
)


# -------------------- Check Variable Availability -------------------- #

# Identify variables missing from the dataset
variaveis_ausentes <- setdiff(
  variaveis_selecionadas,
  names(dados_perdas_SSB)
)

# Stop execution if any selected variable is unavailable
if (length(variaveis_ausentes) > 0) {
  stop(
    paste(
      "The following variables were not found:",
      paste(variaveis_ausentes, collapse = ", ")
    )
  )
}


# =========================================================
# PREPARE VARIABLE TYPES
# =========================================================

# Convert continuous variables to numeric
# Convert categorical variables to factors
dados_perdas_SSB <- dados_perdas_SSB %>%
  mutate(
    across(
      all_of(vars_numericas_SSB),
      ~ as.numeric(as.character(.))
    ),
    across(
      all_of(vars_categoricas_SSB),
      as.factor
    )
  )


# =========================================================
# GENERATE COMPARATIVE TABLE
# =========================================================

# Load required packages
library(dplyr)
library(gtsummary)
library(flextable)

# Generate descriptive statistics according to SSB outcome availability
tabela_perdas_SSB <- dados_perdas_SSB %>%
  select(
    grupo_SSB,
    all_of(variaveis_selecionadas)
  ) %>%
  tbl_summary(
    by = grupo_SSB,
    
    # Define variable types
    type = list(
      all_of(vars_numericas_SSB) ~ "continuous",
      all_of(vars_categoricas_SSB) ~ "categorical"
    ),
    
    # Define descriptive statistics
    statistic = list(
      all_continuous() ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    
    # Define decimal places
    digits = list(
      all_continuous() ~ 2,
      all_categorical() ~ c(0, 1)
    ),
    
    # Display missing data
    missing = "ifany",
    
    # Define variable labels
    label = list(
      pessoasp ~ "People at home",
      comodos ~ "Number of rooms",
      rendafp ~ "Family income (in 2010)",
      peso ~ "Maternal weight",
      pgordura ~ "Maternal body fat percentage",
      morafilhop ~ "Living with children",
      dormitor ~ "Number of bedrooms",
      ativremp ~ "Remunerated activity (mother)",
      aguabeber_new ~ "Drinking water source",
      chefep_new ~ "Head of household",
      sbucal ~ "Self-perception of oral health",
      gengiva ~ "Self-perception of gingival changes"
    )
  ) %>%
  
  # Compare groups using statistical tests
  add_p(
    test = list(
      all_continuous() ~ "t.test",
      all_categorical() ~ "chisq.test"
    ),
    
    # Use Monte Carlo simulation for categorical variables
    test.args = list(
      all_categorical() ~ list(
        simulate.p.value = TRUE,
        B = 10000
      )
    )
  ) %>%
  
  # Format table headers
  modify_header(
    label = "**Characteristic**",
    all_stat_cols() ~ "**{level}**"
  ) %>%
  
  # Add table caption
  modify_caption(
    "**Supplementary Table S3. Baseline characteristics according to availability of early sugar consumption data.**"
  ) %>%
  
  # Bold variable labels
  bold_labels()


# =========================================================
# DISPLAY COMPARATIVE TABLE
# =========================================================

tabela_perdas_SSB

# =========================================================
# EXPORT TABLE TO WORD
# =========================================================

tabela_perdas_SSB %>%
  as_flex_table() %>%
  save_as_docx(
    path = "Supplementary_Table_S3_Losses_SSB.docx"
  )



# =========================================================
# BASE DATASET FOR COMPARISON OF FOLLOW-UP LOSSES - ECC
# =========================================================

# Create groups according to the availability of the ECC outcome
dados_perdas_ECC <- dados %>%
  mutate(
    grupo_ECC = ifelse(
      is.na(ecc),
      "Sem dados do desfecho",
      "Com dados do desfecho"
    ),
    grupo_ECC = factor(
      grupo_ECC,
      levels = c(
        "Com dados do desfecho",
        "Sem dados do desfecho"
      )
    )
  )


# -------------------- Recode Baseline Variables -------------------- #

# Recode household head
dados_perdas_ECC <- dados_perdas_ECC %>%
  mutate(
    chefep_new = case_when(
      chefep == 1 ~ 1,       # Mother is the head
      chefep == 2 ~ 2,       # Partner is the head
      !is.na(chefep) ~ 3,    # Other
      TRUE ~ NA_real_
    ),
    chefep_new = factor(
      chefep_new,
      levels = c(1, 2, 3),
      labels = c(
        "Mother",
        "Partner",
        "Other"
      )
    )
  )


# Recode drinking water source
dados_perdas_ECC <- dados_perdas_ECC %>%
  mutate(
    aguabeber_new = case_when(
      aguabeber == 1 ~ "1",
      aguabeber == 2 ~ "2",
      aguabeber %in% c(3, 5) ~ "3",
      TRUE ~ NA_character_
    ),
    aguabeber_new = factor(
      aguabeber_new,
      levels = c("1", "2", "3"),
      labels = c(
        "Category 1",
        "Category 2",
        "Category 3"
      )
    )
  )


# -------------------- Check Sample Size -------------------- #

# Check total sample size and distribution across groups
nrow(dados_perdas_ECC)

table(
  dados_perdas_ECC$grupo_ECC,
  useNA = "ifany"
)


# =========================================================
# SELECTED BASELINE VARIABLES
# =========================================================

# Continuous variables
vars_numericas_ECC <- c(
  "pessoasp",
  "comodos",
  "rendafp",
  "peso",
  "pgordura"
)

# Categorical variables
vars_categoricas_ECC <- c(
  "morafilhop",
  "dormitor",
  "ativremp",
  "aguabeber_new",
  "chefep_new",
  "sbucal",
  "gengiva"
)

# Combine selected variables
variaveis_selecionadas <- c(
  vars_numericas_ECC,
  vars_categoricas_ECC
)


# -------------------- Check Variable Availability -------------------- #

# Identify variables missing from the dataset
variaveis_ausentes <- setdiff(
  variaveis_selecionadas,
  names(dados_perdas_ECC)
)

# Stop execution if any selected variable is unavailable
if (length(variaveis_ausentes) > 0) {
  stop(
    paste(
      "The following variables were not found:",
      paste(variaveis_ausentes, collapse = ", ")
    )
  )
}


# =========================================================
# PREPARE VARIABLE TYPES
# =========================================================

# Convert continuous variables to numeric
# Convert categorical variables to factors
dados_perdas_ECC <- dados_perdas_ECC %>%
  mutate(
    across(
      all_of(vars_numericas_ECC),
      ~ as.numeric(as.character(.))
    ),
    across(
      all_of(vars_categoricas_ECC),
      as.factor
    )
  )


# =========================================================
# GENERATE COMPARATIVE TABLE
# =========================================================

# Load required packages
library(dplyr)
library(gtsummary)
library(flextable)

# Generate descriptive statistics according to ECC outcome availability
tabela_perdas_ECC <- dados_perdas_ECC %>%
  select(
    grupo_ECC,
    all_of(variaveis_selecionadas)
  ) %>%
  tbl_summary(
    by = grupo_ECC,
    
    # Define variable types
    type = list(
      all_of(vars_numericas_ECC) ~ "continuous",
      all_of(vars_categoricas_ECC) ~ "categorical"
    ),
    
    # Define descriptive statistics
    statistic = list(
      all_continuous() ~ "{mean} ({sd})",
      all_categorical() ~ "{n} ({p}%)"
    ),
    
    # Define decimal places
    digits = list(
      all_continuous() ~ 2,
      all_categorical() ~ c(0, 1)
    ),
    
    # Display missing data
    missing = "ifany",
    
    # Define variable labels
    label = list(
      pessoasp ~ "People at home",
      comodos ~ "Number of rooms",
      rendafp ~ "Family income (in 2010)",
      peso ~ "Maternal weight",
      pgordura ~ "Maternal body fat percentage",
      morafilhop ~ "Living with children",
      dormitor ~ "Number of bedrooms",
      ativremp ~ "Remunerated activity (mother)",
      aguabeber_new ~ "Drinking water source",
      chefep_new ~ "Head of household",
      sbucal ~ "Self-perception of oral health",
      gengiva ~ "Self-perception of gingival changes"
    )
  ) %>%
  
  # Compare groups using statistical tests
  add_p(
    test = list(
      all_continuous() ~ "t.test",
      all_categorical() ~ "chisq.test"
    ),
    
    # Use Monte Carlo simulation for categorical variables
    test.args = list(
      all_categorical() ~ list(
        simulate.p.value = TRUE,
        B = 10000
      )
    )
  ) %>%
  
  # Format table headers
  modify_header(
    label = "**Characteristic**",
    all_stat_cols() ~ "**{level}**"
  ) %>%
  
  # Add table caption
  modify_caption(
    "**Supplementary Table S4. Baseline characteristics according to availability of early childhood caries data.**"
  ) %>%
  
  # Bold variable labels
  bold_labels()


# =========================================================
# DISPLAY COMPARATIVE TABLE
# =========================================================

tabela_perdas_ECC


# =========================================================
# EXPORT TABLE TO WORD
# =========================================================

tabela_perdas_ECC %>%
  as_flex_table() %>%
  save_as_docx(
    path = "Supplementary_Table_S4_Losses_ECC.docx"
  )



# -------------------- End of script -------------------- #
