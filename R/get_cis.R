#' Calculate CIs for a contrast table (emmeans object) given a critical constant
#'
#' @param contrast_table An original `emmGrid` contrast table from emmeans.
#' @param cc Critical constant used to calculate confidence limits.
#'
#' @returns contrast_table - a summary table of the contrasts with the CI info added
#' @details Each estimable contrast receives limits equal to its estimate plus
#' or minus `cc` times its standard error. When emmeans records a polynomial
#' method for the table, printing adds a note about the level spacing or scores.
#' @export
#'
#' @examples
#' data(spacing)
#' # fit model
#' mod <- afex::aov_ez("subj","yield", spacing, within = "spacing", between = "group")
#' sum_emm_btwn <- emmeans::emmeans(mod, "group") # get marginal means
#' con <- list( # define some contrasts
#'             "12vs34" = c(0.5, 0.5, -0.5, -0.5),
#'              "1vs2" = c(1, -1, 0, 0),
#'              "3vs4" = c(0, 0, 1, -1)
#'              )
#' btwn_con <- emmeans::contrast(sum_emm_btwn, con) # get contrast table
#' cc <- cc_ind_t(v_e=12, alpha=0.05) # for example
#' get_cis(btwn_con, cc)
get_cis <- function(contrast_table, cc){
    if (!inherits(contrast_table, "emmGrid")) {
        stop("`contrast_table` must be an original emmGrid object.", call. = FALSE)
    }
    description <- contrast_table@misc$methDesc
    method_note <- if (identical(description, "polynomial contrasts")) {
        paste("For this table, emmeans reports a polynomial method that treats the levels as equally spaced.",
              "When interpreting a trend and its confidence interval, check that equal spacing makes sense for your levels.")
    } else if (identical(description, "normalized polynomial contrasts")) {
        paste("For this table, emmeans reports a normalized polynomial method.",
              "When interpreting a trend and its confidence interval, refer to the scores used for the levels.")
    }
    contrast_table <- summary(contrast_table, infer = c(FALSE, TRUE))
    if (!"estimate" %in% names(contrast_table)) {
        stop("The emmGrid contrast summary must contain an estimate column.", call. = FALSE)
    }
    inherited_limits <- intersect(
        c("lower.CL", "upper.CL", "asymp.LCL", "asymp.UCL"), names(contrast_table)
    )
    contrast_table[inherited_limits] <- NULL
    width <- compute_contrast_ci(cc, contrast_table$SE)
    contrast_table$cc <- cc
    contrast_table$lower <- contrast_table$estimate - width
    contrast_table$upper <- contrast_table$estimate + width
    attr(contrast_table, "mesg") <- c(attr(contrast_table, "mesg"), method_note)
    class(contrast_table) <- unique(c("psyr_contrast_table", class(contrast_table)))
    contrast_table
}
