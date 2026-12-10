Keeper 2.3.0
============

Changes:

1. Added `reviewCasesUsingStratifiedSampling()` and accompanying functions to create reference cohorts using stratified sampling. This greatly reduces the number of profiles to review.

2. Deprecated `computeCohortOperatingCharacteristics()` and added `evaluateCohortUsingReferenceCohort()`. The latter automatically detects whether stratified sampling was used, and applies the appropriate statistics.

3. Now also looking in the `observation` table for disease of interest and hypernym concepts (in both patient profiles and when constructing the sensitive cohort).

4. Argument names for the sensitive and reference cohorts are renamed to be explicit (e.g. to `sentiveCohortTable` and `referenceCohortTable`).

5. Added separate `createSensitiveCohortTable()` and `createReferenceCohortTables()` functions.

Bugfixes:

1. Allowing skipping patient profiles that trigger AI content filters.

2. Fixed running Keeper from a temp cohort table.


Keeper 2.2.0
============

Changes:

1. Adding optional `clinicalDefinition` argument to `reviewCases()` and `generateKeeperConceptSets()`, allowing users to provide more detail on the phenotype.

2. Adding 'hypernym' category to the KEEPER concept sets, with concept(s) broader than the phenotype.
    - `generateKeeperConceptSets()` now includes the hypernym category.
    - In `createSensitiveCohort()`, when there are insufficient people with the disease of interest concepts, we now automatically switch to the hypernyms. The threshold is defined by the new `minDoiPersons` argument (defaults to 100).
    - `generateKeeper()` Now includes the hypernym and its descendants in the prior and post disease windows.

Keeper 2.1.3
============

Bug fixes:

1. Fixed errors on SQL Server, IRIS, BigQuery.

2. Fixed bug in Shiny app where index day was copied from one person to another.

3. Fixed parsing errors for some local LLMs that don't support structured output.

Added unit tests for all supported database platforms.


Keeper 2.1.2
============

Bug fixes:

1. Adding NPV to the output of `computeCohortOperatingCharacteristics()`.


Keeper 2.1.1
============

Bug fixes:

1. Fixed bug in Shiny app where the index day input was carried over from one person to the next.


Keeper 2.1.0
============

Changes:

1. Restricting concept classes for recommended drugs to ingredient or higher.

2. LLM review now clearly marks when the date of onset is unclear.

3. The observation period start and end days are now also stored in the output of `reviewCases()` when `removePii = FALSE`.

4. Added `washoutPeriod`, `type`, and '`stratifyByCertainty` arguments to the `computeCohortOperatingCharacteristics()` function.

5. The `computeCohortOperatingCharacteristics()` now handles recurrent cohorts.

6. Added observations to the presentation category.

7. Switched from `condition_era` to `condition_occurrence`.

8. `generateKeeperConceptSets()` now uses the Hecate Phoebe bulk endpoint to reduce request volume when adding related concepts.


Bug fixes:

1. Added missing 'phenotype' field to the metadata table in `uploadReferenceCohort()`.

2. Fixed error in Shiny app when two standard concepts have the same name.


Keeper 2.0.0
============

This is a complete re-implementation of Keeper. 

Changes:

1. Changed `createKeeper()` to `generateKeeper()`, and made the following changes:

    - The concept set input arguments have been grouped in a single `keeperConceptSets` argument. 
    
    - The output has changed from a human-readable table to a structured intermediary format.
    
    - Removed the 'comorbidities' category from both the input and the output, as this was ill-defined. 
    
    - Replaced `visitContext`, which was a visit spanning day 0, with `visit`, a list of visits in the 30 days prior to 30 days after.
    
    - The `databaseId` argument has been removed. Instead, the database name is extracted from the `cdm_source` table.
    
    - Computes the prevalence of the input cohort in the overall population and stores it in the output table for later computations.

2. Added the `convertKeeperToTable()` to convert the output of `generateKeeper()` to the original human-readable table format.

3. Added the `reviewCases()` function that uses large language models (LLMs) to review Keeper profiles. It Uses the [ellmer](https://ellmer.tidyverse.org/index.html) package to standardize communication with LLMs.

4. Added the `generateKeeperConceptSets()` function that uses LLMs, the OHDSI Vocabulary vector store, and Phoebe to suggest concept sets to be used as input for `generateKeeper()`.

5. Added a Shiny app for human review of Keeper profiles. This can be launched using the `launchReviewerApp()` function. Experts can also deploy the Shiny app on a Shiny server with PostgreSQL backend.

6. Added the `createSensitiveCohort()` function. This creates a cohort based on the Keeper input concept sets which should include everyone in the database who potentially has the phenotype. This cohort can be used to estimate sensitivity (in addition to positive predictive value) of a phenotype algorithm.

7. Added the `uploadReferenceCohort()` and `computeCohortOperatingCharacteristics()` to use a large reference cohort (created by annotating a large sample of a sensitive cohort using LLMs) to evaluate phenotype definitions.


Bugfixes:

1. Avoiding incorrect person IDs due to integer overflow by using strings instead.


Keeper 0.2.1
============

Bugfixes:

1. Fixes error related to temp tables on platforms that require temp table emulation (e.g. DataBricks).


Keeper 0.2.0
============

Changes:

1. Added vignette on selection of concept sets.


Keeper 0.1.0
============

Changes:

1. Change name from 'Keeper' to 'Keeper', and `createKeeper()` to `createKeeper()` for consistency with HADES.

2. Removed `vocabularyDatabaseSchema` argument of `createKeeper()`, which wasn't used, and the vocabulary should be in the CDM schema anyway.

3. Drop dependency on `stringr`.

4. Removed `exportFolder` argument from `createKeeper()`. The function now returns the Keeper output.

5. Keeper output column names now use camelCase in line with Hades recommendations.

6. Adding functions for converting Keeper output into prompts for large language models (LLMs), and for parsing the response of an LLM.
