#' bharatverse: find, compare and combine Indian household surveys
#'
#' Start with these, in order:
#'
#' 1. [list_surveys()] and [describe_survey()]: which surveys exist, what
#'    they measure, and whether your setup can use them.
#' 2. [harmonised_indicators()], [list_topics()] and [crosswalk()]: what can
#'    be compared across surveys, and how each survey measures it.
#' 3. [list_indicators()], [find_indicator()] and [find_variable()]: search
#'    every survey's indicators and variables.
#' 4. [set_data_dir()], then [compare_indicator()]: harmonised estimates from
#'    your microdata. [connect_survey()] and [survey_table()] open any survey.
#' 5. [connect_nfhs()], [compare_nfhs()], [nfhs_history()] and [pool_nfhs()]:
#'    NFHS-1 to NFHS-5 across rounds.
#'
#' @keywords internal
#' @importFrom rlang .data
"_PACKAGE"
