library(Keeper)
library(dplyr)
library(tidyr)
library(ellmer)
library(openxlsx)
source("extras/KeeperEvaluation/ConvertOldToNewFormat.R")


# Settings -------------------------------------------------------------------------------------------------------------

# GPT-o3 running on Azure with prompt withnew prompt
client <- chat_azure_openai(
  endpoint = gsub("/openai/deployments.*", "", keyring::key_get("genai_o3_endpoint")),
  api_version = "2024-12-01-preview",
  model = "o3",
  credentials = function() keyring::key_get("genai_api_gpt4_key")
)
promptSettings <- createPromptSettings()
cacheFolder <- "cacheApril9Prompt"
resultsFile <- "extras/KeeperEvaluation/MetricsO3April9Prompt.xlsx"


# Nemotron Cascade 2 30B running on local LM Studio with original full prompt
client <- chat_openai_compatible(
  base_url = "http://localhost:1234/v1",
  credentials = function() "lm-studio",
  model = "nemotron-cascade-2-30b-a3b"
)
promptSettings <- createPromptSettings()
cacheFolder <- "cacheNemotronCascade2"
resultsFile <- "extras/KeeperEvaluation/MetricsNemotronCascade2.xlsx"

# Gemma 4 31B running on local LM Studio with original full prompt
client <- chat_openai_compatible(
  base_url = "http://localhost:1234/v1",
  credentials = function() "lm-studio",
  model = "google/gemma-4-31b"
)
promptSettings <- createPromptSettings()
cacheFolder <- "cacheGemma4"
resultsFile <- "extras/KeeperEvaluation/MetricsGemma4.xlsx"

# Gemma 4 26B A4B running on local LM Studio with full prompt
client <- chat_openai_compatible(
  base_url = "http://localhost:1234/v1",
  credentials = function() "lm-studio",
  model = "google/gemma-4-26b-a4b"
)
promptSettings <- createPromptSettings()
cacheFolder <- "cacheGemma4_26BA4B"
resultsFile <- "extras/KeeperEvaluation/MetricsGemma4_26BA4B.xlsx"

# qwen/qwen3.6-27b running on local LM Studio with full prompt
client <- chat_openai_compatible(
  base_url = "http://localhost:1234/v1",
  credentials = function() "lm-studio",
  model = "qwen/qwen3.6-27b"
)
promptSettings <- createPromptSettings()
cacheFolder <- "cacheQwen36_27B"
resultsFile <- "extras/KeeperEvaluation/MetricsQwen36_27B.xlsx"

# qwen/qwen3.6-35b 6-bit quant running on local LM Studio with full prompt
client <- chat_openai_compatible(
  base_url = "http://localhost:1234/v1",
  credentials = function() "lm-studio",
  model = "qwen/qwen3.6-35b-a3b:2"
)
promptSettings <- createPromptSettings()
cacheFolder <- "cacheQwen36_35B_Q6"
resultsFile <- "extras/KeeperEvaluation/MetricsQwen36_35B_Q6.xlsx"

# qwen/qwen3.6-35b 8-bit quant running on local LM Studio with full prompt
client <- chat_openai_compatible(
  base_url = "http://localhost:1234/v1",
  credentials = function() "lm-studio",
  model = "qwen/qwen3.6-35b-a3b"
)
promptSettings <- createPromptSettings()
cacheFolder <- "cacheQwen36_35B_Q8"
resultsFile <- "extras/KeeperEvaluation/MetricsQwen36_35B_Q8.xlsx"

# Gemma 4 26B A4B QAT (4 bit) running on local LM Studio with full prompt
client <- chat_lmstudio(
  model = "google/gemma-4-26b-a4b-qat",
  system_prompt = NULL
)
promptSettings <- createPromptSettings()
cacheFolder <- "cacheGemma4_26BA4B_QAT"
resultsFile <- "extras/KeeperEvaluation/MetricsGemma4_26BA4B_QAT.xlsx"
options("force_unstructured" = TRUE)

# qwen/qwen3.8-27b 8-bit quant running on local LM Studio with full prompt
client <- chat_openai_compatible(
  base_url = "http://localhost:1234/v1",
  credentials = function() "lm-studio",
  model = "qwen/qwen3.8-27bb"
)
promptSettings <- createPromptSettings()
cacheFolder <- "cacheQwen38_27B_Q8"
resultsFile <- "extras/KeeperEvaluation/MetricsQwen38_27B_Q8.xlsx"

# qwen/qwen3.8-27b splash running on local LM Studio with full prompt
client <- chat_openai_compatible(
  base_url = "http://localhost:1234/v1",
  credentials = function() "lm-studio",
  model = "qwen3.8-27b-splash"
)
promptSettings <- createPromptSettings()
cacheFolder <- "cacheQwen38_27B_splash"
resultsFile <- "extras/KeeperEvaluation/MetricsQwen38_27B_splash.xlsx"
options("force_unstructured" = TRUE)

# Claude Sonnet 5
client <- Helios::chat_jnj_bedrock(
  model = "us.anthropic.claude-sonnet-5",
  api_key = keyring::key_get("genai_bedrock_key"),
  echo = "none"
)
promptSettings <- createPromptSettings()
cacheFolder <- "cacheSonnet5"
resultsFile <- "extras/KeeperEvaluation/MetricsSonnet5.xlsx"

# GPT-6.1-Sol - Default reasoning effort
client <- chat_azure_openai(
  endpoint = keyring::key_get("genai_gpt5_endpoint"),
  api_version = "2025-03-01-preview",
  model = "gpt-6.1-sol",
  credentials = function() keyring::key_get("genai_api_gpt5_key"),
  echo = "none"
)
promptSettings <- createPromptSettings()
cacheFolder <- "cacheGpt61Sol"
resultsFile <- "extras/KeeperEvaluation/MetricsGpt61Sol.xlsx"

# Qwen 4 35B nvfp4
client <- ellmer::chat_ollama(
  model = "qwen4:35b-a3b-nvfp4",
  echo = "none"
)
# client$chat("What is the capital of the Netherlands?")
promptSettings <- createPromptSettings()
cacheFolder <- "cacheQwen4nvfp4"
resultsFile <- "extras/KeeperEvaluation/MetricsQwen4nvfp4.xlsx"

# Qwen 4 35B oQ8e
client <- chat_openai_compatible(
  base_url = "http://localhost:8000/v1",
  model = "mlx-community/Qwen4-35B-A3B-oQ8e-mtp",
  credentials = function() keyring::key_get("omlx_key") 
)
# client$chat("What is the capital of the Netherlands?")
promptSettings <- createPromptSettings()
cacheFolder <- "cacheQwen4oQ8e"
resultsFile <- "extras/KeeperEvaluation/MetricsQwen4oQ8e.xlsx"

# Gemini-3.8-flash
client <- Helios::chat_jnj_gemini(
  model = "gemini-3.8-flash",
  credentials = function() keyring::key_get("genai_gemini_key")
)
promptSettings <- createPromptSettings()
cacheFolder <- "cacheGemini38Flash"
resultsFile <- "extras/KeeperEvaluation/MetricsGemini38Flash.xlsx"

# MedGemma 2 (26B 8 bit)
client <- chat_openai_compatible(
  base_url = "http://localhost:8000/v1",
  model = "medgemma-2-26B-A4B-it-MLX-8bit",
  credentials = function() keyring::key_get("omlx_key") 
)
promptSettings <- createPromptSettings()
cacheFolder <- "cacheMedGemma2"
resultsFile <- "extras/KeeperEvaluation/MetricsMedGemma2.xlsx"

# Load development set -------------------------------------------------------------------------------------------------
keeperFile <- "../keeperllmeval/KEEPER_results_all_redux.xlsx"
keeper <- read.xlsx(keeperFile) |>
  tibble() |>
  SqlRender::snakeCaseToCamelCaseNames() |>
  rename(cohortId = "cohortid", 
         cohortName = "cohortname",
         goldStandard = "adjudicated.case.status.(yes.=.true.positive,.no.=.false.positive,.i.don't.know.=.uncertain)")

# PersonID is interpreted as numeric by openxlsx, but number is too large, leading to loss of precision. 
# We therefore use a sequential number instead:
keeper <- keeper |>
  select(-"personid") |>
  mutate(personId = as.character(row_number())) 

# Run Keeper LLM review ------------------------------------------------------------------------------------------------
groups <- keeper |>
  group_by(cohortName) |>
  group_split()

allResults <- list()
# group = groups[[1]]
# group = group[13, ]
for (group in groups) {
  message("Evaluating ", group$cohortName[1])
  newFormat <- convertKeeperTableToKeeper(group)
  result <- reviewCases(keeper = newFormat,
                        settings = promptSettings,
                        phenotypeName = group$cohortName[1],
                        client = client,
                        cacheFolder = cacheFolder)
  allResults[[length(allResults) + 1]] <- result |>
    mutate(diseaseName = group$cohortName[1])
}

allResults <- bind_rows(allResults)

# Compare to gold standard ---------------------------------------------------------------------------------------------
computeCohensKappa <- function(agreement) {
  return((agreement - 0.5) / 0.5)
}
perPersonId <- allResults |>
  rename(system = "isCase", personId = "generatedId") |>
  inner_join(keeper |>
               select("personId", "goldStandard"),
             by = join_by(personId)) |>
  mutate(goldStandard = tolower(goldStandard)) |>
  filter(!is.na(system), !grepl("know", goldStandard)) |>
  mutate(system = if_else(grepl("know", system), "no", system)) |>
  mutate(type = case_when(
    goldStandard == "yes" & system == "yes" ~ "TP",
    goldStandard == "yes" & system == "no" ~ "FN",
    goldStandard == "no" & system == "no" ~ "TN",
    goldStandard == "no" & system == "yes" ~ "FP"
  )) |>
  select("personId", "diseaseName", "system", "certainty", "goldStandard", "type")

computeOperatingCharacteristics <- function(perPersonDataFrame) {
  overall <- perPersonDataFrame |>
    group_by(type) |>
    summarise(count = n(), .groups = "drop") |>
    pivot_wider(names_from = type, values_from = count) |>
    mutate(
      sens = TP / (TP + FN),
      spec = TN / (TN + FP),
      ppv = TP / (TP + FP),
      npv = TN / (TN + FN),
      agree = (TP + TN) / (TP + FP + TN + FN),
      kappa = computeCohensKappa((TP + TN) / (TP + FP + TN + FN))
    )
  return(overall)
}
overall <- computeOperatingCharacteristics(perPersonId)

# Save to Excel file:
workbook <- createWorkbook()
addWorksheet(workbook, sheetName = "Overall")   
addWorksheet(workbook, sheetName = "Per person ID")  
writeData(workbook, sheet = "Overall", x = overall) 
writeData(workbook, sheet = "Per person ID", x = perPersonId) 
freezePane(workbook, sheet = "Per person ID", firstActiveRow = 2)
num2dec <- createStyle(numFmt = "0.00")  
addStyle(workbook,
         sheet = "Overall",
         style = num2dec,
         rows = c(2),
         cols = 5:10, 
         gridExpand = TRUE)  
saveWorkbook(workbook, file = resultsFile, overwrite = TRUE)

overall


# Aanalyse certainty results ----------------------------------------------------
allResults |>
  group_by(isCase, certainty) |>
  summarise(n())

ch <- computeOperatingCharacteristics(filter(perPersonId, certainty == "high"))
cl <- computeOperatingCharacteristics(filter(perPersonId, certainty == "low"))
ch$certainty <- "high"
cl$certainty <- "low"
bind_rows(ch, cl)


