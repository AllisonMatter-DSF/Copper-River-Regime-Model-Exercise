#' Scale Statewide BEGs bounds by Kenai Smsy for plotting
#'
#' Create a data frame for geom_rug in OYP, ORP and EY plots
#'
#' @param Comp_Smsy Smsy for the stock to be plotted
#'
#' @return Data frame with columns lb_Kenai and ub_Kenai representing statewide bounds relative to Kenai Smsy.
#'
#' @examples
#' get_BEGbounds(5000)
#'
#' @export
get_BEGbounds <- function(Comp_Smsy){
  dat_chinBEGs %>% dplyr::mutate(lb_Kenai = Comp_Smsy*lb/Smsy,
                                 ub_Kenai = Comp_Smsy*ub/Smsy)
}


# Modified function to include values of SY and S.msy to be used with the plot_ey() and plot_profile() functions

#' Creates a dataset for plotting OYP, ORP and EY plots
#'
#' This function creates a dataframe that can be used by plot_profile()
#'
#' @param post_dat An jagsUI object with nodes lnalpha, beta, S.msy, lnalpha.c from which you want to simulate SR relationships.
#'
#' @return A data.frame
#'
#' @examples
#' get_profile(post)
#' lapply(1:2, get_profile, post_dat = post)
#'
#' @export
get_profile <- function(post_dat){
  samples <- post_dat$mcmc.info$n.chains * post_dat$mcmc.info$n.samples 
  
  temp <-
    data.frame(beta = post_dat$sims.list[["beta"]], 
               lnalpha = post_dat$sims.list[["lnalpha"]],
               S.msy = post_dat$sims.list[["S.msy"]],
               lnalpha.c = post_dat$sims.list[["lnalpha.c"]]) %>%
    as.data.frame() %>%
    dplyr::mutate(R.msy = S.msy * exp(lnalpha.c - beta * S.msy),
                  R.max = 1/beta * exp(lnalpha.c - 1),
                  MSY = R.msy - S.msy) %>%
    dplyr::as_tibble() %>%
    tibble::rownames_to_column(var = "id_var")
  
  s <- seq(0, median(temp$S.msy) * 4, by = median(temp$S.msy) * 4 / 1000)
  
  dplyr::inner_join(temp,
                    data.frame(id_var = as.character(rep(1:samples, each = length(s))), 
                               s = rep(s, samples), stringsAsFactors = FALSE),
                    by = "id_var",
                    multiple = "all") %>%
    dplyr::mutate(Rs = s  * exp(lnalpha.c  - beta * s),
                  #Rsr = s * exp(lnalpha.c.recent - beta * s),
                  SY = Rs - s,
                  #SYr = Rsr - s,
                  OYP70 = (SY - 0.7 * MSY) > 0,
                  OYP80 = (SY - 0.8 * MSY) > 0,
                  OYP90 = (SY - 0.9 * MSY) > 0,
                  ORP70 = (Rs - 0.7 * R.max) > 0,
                  ORP80 = (Rs - 0.8 * R.max) > 0,
                  ORP90 = (Rs - 0.9 * R.max) > 0,
                  OFP70 = (SY - 0.7 * MSY) < 0 & (s < S.msy),
                  OFP80 = (SY - 0.8 * MSY) < 0 & (s < S.msy),
                  OFP90 = (SY - 0.9 * MSY) < 0 & (s < S.msy)) %>%
    dplyr::select(s, dplyr::starts_with("O"),SY,S.msy) %>%
    dplyr::group_by(s) %>%
    dplyr::summarise(across(starts_with("O"), function(x) mean(x, na.rm = TRUE)),
                     median.SY = median(SY, na.rm = TRUE),
                     p25.SY = quantile(SY, probs = 0.25, na.rm = TRUE),
                     p75.SY = quantile(SY, probs = 0.75, na.rm = TRUE),
                     S.msy = median(S.msy))
}

#' Identify parameters with questionable convergence.
#'
#' Return parameters from a RJags posterior object with an Rhat that exceed a user specified cutoff.
#'
#' @param post JagsUI posterior object
#' @param cutoff returns parameters with an Rhat that exceeds the cutoff.
#'
#' @return a list with 2 elements.  The parameters with a Rhat exceeding the cutoff and the Rhat values forming the 90%+ quartiles.
#'
#' @examples
#' get_Rhat(post)
#'
#' @export
get_Rhat <- function(post, cutoff = 1.01){
  temp <- post$summary[, colnames(post$summary) == "Rhat"]
  list(data.frame(
    "Rhat" = post$summary[, "Rhat"][post$summary[, "Rhat"] > cutoff & !is.na(post$summary[, "Rhat"])]),
    "R^ quantiles" = quantile(post$summary[!is.na(post$summary[, "Rhat"]), colnames(post$summary) == "Rhat"],
                              probs = seq(0.9, 1, by = .01), na.rm = TRUE))
}


