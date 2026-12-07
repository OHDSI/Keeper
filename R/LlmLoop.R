# Copyright 2026 Observational Health Data Sciences and Informatics
#
# This file is part of Keeper
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

CONTENT_FILTER <- "CONTENT_FILTER"

#' Review Keeper profiles using an LLM
#'
#' @param keeper      Output from the [generateKeeper()] function.
#' @param settings    Prompt creating settings as created using the [createPromptSettings()] function.
#' @param phenotypeName The name of the disease to use in the prompt. If not provided, the name in the Keeper input will
#'                      be used.
#' @param clinicalDefinition Optionally prove a text blob with the definition and any other information about the
#'                            phenotype.
#' @template Client
#' @template CostTracker
#' @param cacheFolder A folder where the LLM responses are cached. If the process terminates for some
#'                    reason, it can pick up where it left off using the cache.
#' @param skipOnContentFilter Skip a profile if it causes a content filter error? IF FALSE, will throw an error instead.
#'
#' @returns
#' A tibble with these columns:
#'
#' - `generatedId`
#' - `isCase`, with possible values "yes" or "no",
#' - `certainty`, certainty of the LLM in its decision, can be "high" or "low".
#' - `justification`, written by the LLM.
#' - `cohortPrevalence`, prevalence of the cohort in the entire population.
#' - `model`, the LMM used to review.
#' - `keeperVersion`, the version of the Keeper package.
#' 
#' When the Keeper profiles were generated with `removePii = FALSE`, the following columns are also included:
#' 
#' - `personId`
#' - `cohortStartDate`
#'
#' @export
reviewCases <- function(keeper,
                        settings = createPromptSettings(),
                        phenotypeName = NULL,
                        clinicalDefinition = NULL,
                        client,
                        costTracker = createCostTracker(),
                        cacheFolder,
                        skipOnContentFilter = TRUE) {
  errorMessages <- checkmate::makeAssertCollection()
  checkmate::assertDataFrame(keeper, add = errorMessages)
  checkmate::assertNames(colnames(keeper), must.include = c(
    "generatedId",
    "startDay",
    "endDay",
    "conceptId",
    "conceptName",
    "category",
    "target",
    "extraData"
  ), add = errorMessages)
  checkmate::assertClass(settings, "PromptSettings", add = errorMessages)
  checkmate::assertCharacter(phenotypeName, len = 1, null.ok = TRUE, add = errorMessages)
  checkmate::assertCharacter(clinicalDefinition, null.ok = TRUE, add = errorMessages)
  checkmate::assertR6(client, "Chat", add = errorMessages)
  checkmate::assertClass(costTracker, "CostTracker", add = errorMessages)
  checkmate::assertCharacter(cacheFolder, add = errorMessages)
  checkmate::assertLogical(skipOnContentFilter, len = 1, add = errorMessages)
  checkmate::reportAssertions(collection = errorMessages)
  
  if (!is.null(clinicalDefinition)) {
    if (settings$legacy) {
      warning("The clinicalDefinition argument is ignored when using the legacy prompt settings.")
    }
    clinicalDefinition <- paste(clinicalDefinition, collapse = "\n")
  }
  
  startTime <- Sys.time()
  startCost <- costTracker$amount
  
  maxRetries <- 5
  
  keeperSplit <- split(keeper, keeper$generatedId)
  
  if (!dir.exists(cacheFolder)) {
    dir.create(cacheFolder)
  }
  
  nPersons <- length(keeperSplit)
  results <- list()
  for (i in seq_along(keeperSplit)) {
    message(sprintf("Reviewing person %d of %d", i, nPersons))
    if (i %% 100 == 0) {
      message(sprintf("- Cost so far: $%0.2f", costTracker$amount))
    }
    keeperSubset <- keeperSplit[[i]]
    if (is.null(phenotypeName)) {
      phenotype <- keeperSubset |>
        filter(.data$category == "phenotype") |>
        pull(.data$conceptName)
    } else {
      phenotype <- phenotypeName
    }
    
    responseFileName <- generateCacheFileName(phenotype, keeperSubset$generatedId[1], cacheFolder)
    if (file.exists(responseFileName)) {
      if (settings$legacy) {
        response <- paste(readLines(responseFileName), collapse = "\n")
      } else {
        response <- jsonlite::read_json(responseFileName)
      }
    } else {
      systemPrompt <- createSystemPrompt(settings = settings, 
                                         phenotypeName = phenotype,
                                         clinicalDefinition = clinicalDefinition)
      if (settings$legacy) {
        prompt <- createLegacyPrompt(
          settings = settings,
          phenotypeName = phenotype,
          subset = keeperSubset
        )
      } else {
        prompt <- createPrompt(
          settings = settings,
          subset = keeperSubset
        )
      }
      
      # Store full prompt for easy review:
      fullPrompt <- sprintf("[System Prompt]\n%s\n[Prompt]\n%s", systemPrompt, prompt)
      promptFileName <- generateCacheFileName(phenotype, keeperSubset$generatedId[1], cacheFolder, type = "prompt")
      writeLines(fullPrompt, promptFileName)
      
      if (settings$legacy) {
        response <- tryCatch({
          queryLlm(prompt = prompt,
                   systemPrompt = systemPrompt,
                   llmClient = client,
                   costTracker = costTracker)
        },
        ContentFilterError = function(e) {
          if (skipOnContentFilter) {
            CONTENT_FILTER
          } else {
            stop(e)
          }
        })
        writeLines(response, responseFileName)
      } else {
        response <- tryCatch({
          queryLlm(prompt = prompt,
                             systemPrompt = systemPrompt,
                             llmClient = client,
                             costTracker = costTracker,
                             outputType = ellmer::type_object(
                               justification = ellmer::type_string(),
                               verdict = ellmer::type_enum(values = c("Yes", "No")),
                               certainty = ellmer::type_enum(values = c("High", "Low")),
                               day_of_onset = ellmer::type_integer()
                             ))
        },
        ContentFilterError = function(e) {
          if (skipOnContentFilter) {
            CONTENT_FILTER
          } else {
            stop(e)
          }
        })
        jsonlite::write_json(response, responseFileName)
      }
    }
    if (unlist(response)[[1]] == CONTENT_FILTER) {
      warning("Encountered content filter. Skipping profile")
      results[[i]] <- NULL
      next
    }
    if (settings$legacy) {
      parsedResponse <- parseLegacyLlmResponse(response, noMatchIsInsufficientInformation = FALSE)
    } else {
      parsedResponse <- parseLlmResponse(response, noMatchIsInsufficientInformation = FALSE)
    }
    
    cohortPrevalence <-  keeperSubset |>
      filter(.data$category == "cohortPrevalence") |>
      pull(.data$conceptName) |>
      as.numeric()
    
    resultsRow <- tibble(
      generatedId = keeperSubset$generatedId[1],
      phenotype = phenotype
    ) |> 
      bind_cols(parsedResponse) |>
      mutate(
        cohortPrevalence = cohortPrevalence,
        model = client$get_model(),
        keeperVersion = as.character(packageVersion("Keeper"))
      )
    if ("personId" %in% keeperSubset$category) {
      personId <-  keeperSubset |>
        filter(.data$category == "personId") |>
        pull(.data$conceptName) 
      cohortStartDate <-  keeperSubset |>
        filter(.data$category == "cohortStartDate") |>
        pull(.data$conceptName) 
      observationPeriod <-  keeperSubset |>
        filter(.data$category == "observationPeriod")
      resultsRow <- resultsRow |>
        mutate(
          personId = personId,
          cohortStartDate = cohortStartDate,
          observationPeriodStartDay = observationPeriod$startDay,
          observationPeriodEndDay = observationPeriod$endDay
        )
    }
    results[[i]] <- resultsRow
  }
  delta <- Sys.time() - startTime
  message(paste0(
    "Reviewing cases took ",
    round(delta, 1),
    " ",
    attr(delta, "units"),
    " and cost $",
    round(costTracker$amount - startCost, 2)
  ))
  attr(results, "cost") <- costTracker$amount
  return(bind_rows(results))
}

generateCacheFileName <- function(phenotypeName, generatedId, cacheFolder, type = "response") {
  phenotypeString <- gsub("[^[:alnum:]]", "", phenotypeName)
  phenotypeString <- truncateString(phenotypeString)
  fileName <- sprintf(
    "%s_p%s",
    phenotypeString,
    generatedId
  )
  if (type != "response") {
    fileName <- paste(fileName, type, sep = "_")
  }
  fileName <- paste(fileName, "txt", sep = ".")
  return(file.path(cacheFolder, fileName))
}

truncateString <- function(string, maxLength = 50) {
  if (nchar(string) <= maxLength) {
    return(string)
  }
  removedString <- substr(string, maxLength - 4, nchar(string))
  hash <- sprintf(
    "%04x",
    sum(utf8ToInt(removedString)) %% 65536
  )
  return(paste0(substr(string, 1, maxLength - 4), hash))
}
