#' Participant profiles from the 2024 American National Election Studies
#'
#' Each row describes one respondent to the ANES 2024 Time Series Study.
#' Use [llm_persona_overview()] to compare profiles and [llm_persona_split()]
#' to read one respondent's answers. FocusGroup and LLMRpanel include the
#' same data.
#'
#' @format A data frame with 100 rows and 123 columns. The first 122 columns
#'   hold text. The prefixes identify groups of questions.
#'   \itemize{
#'     \item `demo_` covers 17 demographic fields, including age band and
#'       census region.
#'     \item `att_id_` covers 9 items on political identity and voting.
#'     \item `att_aff_` gives 18 feeling thermometer ratings on a 0-100 scale.
#'     \item `att_eval_` covers 14 evaluations of government and economic
#'       conditions.
#'     \item `att_iss_` gives positions on 47 policy issues.
#'     \item `att_val_` covers 17 items on trust and political values.
#'   }
#'   Answers retain the ANES value labels. Six seven-point scales give the
#'   rating and both endpoints in words. Missing and inapplicable answers
#'   are `NA`. The numeric column `ideology_score` orders the rows from
#'   liberal to conservative.
#'
#'   The `dictionary` attribute links column names to ANES variables and
#'   question wording. See `wording_status` for the source of each question.
#'   The `demographic_fields` attribute lists the demographic columns.
#'   The `build` and `build_audit` attributes document how the data were
#'   prepared and how many answers are missing in each column.
#'
#' @details
#' The sample illustrates a range of views. It has no survey weights and
#' cannot support population estimates. Each of the 4,710 eligible respondents
#' completed both the pre-election and post-election interviews without using
#' a paper questionnaire in either one. They answered at least 75 percent of
#' the selected items. The first profiles covered
#' categories of party identification, race and ethnicity, and ideology.
#' Each later profile was chosen to maximize its minimum Gower distance
#' (a measure of dissimilarity) from the profiles already selected.
#' Each profile keeps one person's answers and omits respondent identifiers.
#'
#' A graded response model fit to 89 attitude items estimates
#' `ideology_score`. The scores are standardized across all eligible
#' respondents. The build scripts are in `data-raw/anes_2024_personas/`
#' in the FocusGroup source package.
#'
#' @source American National Election Studies. 2026. *ANES 2024 Time Series
#'   Study Full Release* \[dataset and documentation\]. May 19, 2026 version.
#'   \url{https://electionstudies.org/data-center/2024-time-series-study/}.
#'   Please cite ANES when using these profiles. ANES bears no responsibility
#'   for the analyses or interpretations presented here.
#' @examples
#' data(anes_2024_personas, package = "LLMR")
#' dim(anes_2024_personas)
#' head(llm_persona_overview(anes_2024_personas))
"anes_2024_personas"
