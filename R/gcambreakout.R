#' gcambreakout: Break Out Regions and Subregions in the GCAM Data System
#'
#' Tools to break out new regions ([breakout_regions()]) and subregions
#' ([breakout_subregions()]) in the `gcamdata` input system of the Global Change
#' Analysis Model (GCAM), and to undo those changes ([restore()]).
#'
#' @section Links:
#' * Github: <https://github.com/JGCRI/gcambreakout>
#' * Webpage: <https://jgcri.github.io/gcambreakout/>
#'
#' @keywords internal
"_PACKAGE"

#' @importFrom stats na.omit
NULL

# Column names used in dplyr pipelines and lazy-loaded package data
utils::globalVariables(c("GCAM_region", "origin.region", "module", "type",
                         "share", "mapping_modules"))
