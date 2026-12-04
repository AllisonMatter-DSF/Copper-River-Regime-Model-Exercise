#' Plots of composition and abundance by age
#'
#' Faceted plot of age at maturity, age composition and total run by age.  Observed age composition is also plotted.
#'
#' @param post_dat The SRA model jagsUI ouput
#' @param firstyr The first year of data collection (Defaults to 1980 for Copper River Chinook)
#'
#' @return A figure
#'
#' @examples
#' plot_age(post, 1)
#'
#' @export
plot_age <- function(post_dat, firstyr = 1980){
  x=post_dat[["data"]][["x"]]
  n.a=rowSums(x)  #effective sample size
  Q.obs <- dplyr::as_tibble(x/n.a) %>%
    tibble::rownames_to_column(var = "year") %>%
    tidyr::pivot_longer(-year, names_to = "age0", values_to = "prop") %>%
    dplyr::group_by(year) %>%
    dplyr::mutate(age = paste0("Age-", gsub("q(\\d)", "\\1", age0)),
                  year = firstyr - 1 + as.numeric(year)) %>%
    dplyr::arrange(year, desc(age)) %>%
    dplyr::mutate(prop = cumsum(prop),
                  plot = "Age Composition") %>%
    dplyr::ungroup(year)

  get_array <- function(post_dat, node, statistic = "mean"){
    pattern <- paste0("^", node, "\\[\\d+,\\d\\]")
    df <-
      post_dat[["summary"]] %>%
      as.data.frame() %>%
      tibble::rownames_to_column() %>%
      dplyr::filter(grepl(pattern, rowname)) %>%
      dplyr::mutate(yr = as.numeric(gsub(".*\\[(\\d+),\\d\\]", "\\1", rowname)),
                    age = paste0("Age-", post_dat$data$a.min - 1 + as.numeric(gsub(".*\\[\\d+,(\\d)\\]", "\\1", rowname)))) %>%
      dplyr::select("yr", "age", prop = all_of(statistic))
    df
  }

  P.mn <- get_array(post_dat, "p") %>%
    dplyr::mutate(plot = "Age-at-Maturity") %>%
    filter(yr != max(yr))
  Q.mn <- get_array(post_dat, "q") %>%
    dplyr::mutate(plot = "Age Composition") %>%
    filter(yr != max(yr))
  N.mn <- get_array(post_dat, "N.ta") %>%
    dplyr::mutate(plot = "Total Run") %>%
    filter(yr != max(yr))
  
  pi.mn <- get_array(post_dat, "pi.y") %>%
    dplyr::arrange(yr, desc(age)) %>%
    dplyr::group_by(yr) %>%
    dplyr::mutate(prop = cumsum(prop), 
                  plot = "Age-at-Maturity",
                  year = firstyr - post_dat$data$a.max + yr) %>%
    dplyr::ungroup(year) %>%
    dplyr::filter(age != paste0("Age-", post_dat$data$a.min)) %>%
    filter(year != max(year))

  dplyr::bind_rows(P.mn, Q.mn, N.mn) %>%
    dplyr::mutate(year = (plot != c("Age-at-Maturity")) * (firstyr - 1 + yr) + (plot == c("Age-at-Maturity")) * (firstyr - 1 - post_dat$data$a.max + yr)) %>%
    ggplot2::ggplot(ggplot2::aes(x = year, y = prop, alpha = age)) +
    ggplot2::geom_area() +
    ggplot2::facet_grid(plot ~ ., scales = "free", switch = "y") +
    ggplot2::scale_x_continuous(breaks = seq(firstyr - 1 - post_dat$data$a.max, 2022, 3), minor_breaks = NULL) +
    ggplot2::scale_y_continuous(minor_breaks = NULL, labels = scales::comma) +
    ggplot2::geom_point(data = Q.obs, size = 3) +
    ggplot2::geom_line(data = pi.mn, ggplot2::aes(alpha = NULL, color = age), linewidth = 0.75, linetype = "dashed") +
    ggplot2::scale_color_manual(values = rep("black", 4), guide = "none") +
    
    #    ggplot2::scale_alpha_discrete(name = NULL, labels = c("Age-3", "Age-4", "Age-5", "Age-6")) +
    ggplot2::labs(y = NULL, x = "Year") +
    ggplot2::theme_bw() +
    ggplot2::theme(strip.background = ggplot2::element_rect(colour="white", fill="white"), strip.placement = "outside")
}

#' Plot of Chinook BEG ranges relative to Smsy in Alaska.
#'
#' Function plots existing Chinook BEG ranges relative to Smsy for several Alaskan stocks.
#' Information about a proposed goal range will be plotted in a different color.
#'
#' @param existing dat_chinBEGs or another dataframe with 5 columns: Region(num), Stock(char), Smsy(num), lb (num), ub(num)
#' @param new a data frame with the columns specified above.
#'
#' @return A figure
#'
#' @examples
#' df <- data.frame("region" = 3,
#'                  "stock" = "Salcha",
#'                  "Smsy" = 4831,
#'                  "lb" = 3300,
#'                  "ub" = 6500,
#'                  "source" = "",
#'                  stringsAsFactors = FALSE)
#' plot_chinBEGs(dat_chinBEGs, df)
#'
#' @export
plot_chinBEGs <- function(path = ".//chinBEGs.rds", new_goal = NULL, highlight = NULL){
  existing <- readRDS(file = path)
  
  temp1  <- 
    if(!is.null(new_goal)){
      dplyr::bind_rows(existing %>% dplyr::mutate(id = "Current goals"),
                       new_goal %>% dplyr::mutate(id = "Proposed goal(s)")) %>%
        filter(!(stock == new_goal$stock & id == "Current goals"))} else
          {existing %>% dplyr::mutate(id = "Current goals")}
  
  temp2  <- 
    if(is.null(highlight)){temp1} else
    {temp1 %>% dplyr::mutate(id = ifelse(stock %in% highlight, "Under consideration", "Statewide Chinook goals"))}

  temp3 <- 
    temp2 %>%
    dplyr::mutate(lb_p = lb / Smsy,
                  ub_p = ub / Smsy)

  ggplot2::ggplot(temp3, ggplot2::aes(x = 1, xmin = lb_p, xmax = ub_p, y = stock, color = id)) +
    ggplot2::geom_errorbarh(linetype = 1, linewidth = 1) +
    ggplot2::geom_label(ggplot2::aes(x = lb_p + 0.15, label = stock), show.legend = FALSE) +
    ggplot2::scale_x_continuous(breaks = seq(0, 3, 0.2)) +
    ggplot2::scale_y_discrete(breaks = NULL, limits = unique(temp3$stock[rev(order(temp3$lb_p))])) +
    ggplot2::labs(x = expression(multiples~of~S[MSY]), y = "Chinook salmon stock") +
    ggplot2::theme(legend.position = "bottom", legend.title=ggplot2::element_blank())
}



#' Model fit plots
#'
#' Produces a faceted plot of inriver run and escapement with the appropriately scaled indices of abundance that were used as inputs to the model.
#'
#' @param post_dat jagsUI posterior object
#' @param firstyr The first year of data collection (Defaults to 1980 for Copper River Chinook)
#'
#'
#' @return A figure
#'
#' @examples
#' plot_fit(post)
#'
#' @export
plot_fit <- function(post_dat, firstyr = 1980){
  lut <- data.frame(index_name = c("Subistance", "Dipnet", "Mark Recapture",  "Gulkana air", "Gulkana tower"),
                    name = factor(c(rep("InriverRun", 3), rep("Escapement", 2)),
                                  levels = c("InriverRun", "Escapement"),
                                  labels = c("Inriver Run", "Escapement")),
                    stringsAsFactors = FALSE)
  
  qhat1 <-
    data.frame(index_name = c("Subistance", "Gulkana air", "Gulkana tower"),
               q = c(post_dat[["q50"]][["q.subas"]], 
                     post_dat[["q50"]][["q.air"]], 
                     post_dat[["q50"]][["q.tower"]]),
               stringsAsFactors = FALSE)

  indicies1 <-
    data.frame(post_dat[["data"]][["subas"]],
               post_dat[["data"]][["gka.air"]],
               post_dat[["data"]][["gka.tower"]]) %>%
    as.data.frame() %>%
    setNames(c("Subistance", "Gulkana air", "Gulkana tower")) %>%
    tibble::rownames_to_column(var = "year") %>%
    dplyr::mutate(year = firstyr - 1 + as.numeric(year)) %>%
    tidyr::gather(index_name, raw, -year) %>%
    dplyr::left_join(qhat1, by = "index_name") %>%
    dplyr::mutate(value = ifelse(!is.na(q), raw/q, raw)) %>%
    dplyr::left_join(lut, by = "index_name") %>% 
    dplyr::filter(year != max(year))
  
  qhat2 <-
    data.frame(index_name = rep("Dipnet", post$data$Y),
               year = firstyr:(firstyr - 1 + post$data$Y),
               stringsAsFactors = FALSE) %>%
               mutate(
                 q = ifelse(year <= 1999, post_dat[["q50"]][["q.dnas1"]],
                            ifelse(year <= 2009, post_dat[["q50"]][["q.dnas2"]], post_dat[["q50"]][["q.dnas3"]]))
               )
  
  indicies2 <-
    data.frame(post_dat[["data"]][["dnas"]]) %>%
    as.data.frame() %>%
    setNames(c("Dipnet")) %>%
    tibble::rownames_to_column(var = "year") %>%
    dplyr::mutate(year = firstyr - 1 + as.numeric(year)) %>%
    tidyr::gather(index_name, raw, -year) %>%
    dplyr::left_join(qhat2, by = c("index_name", "year")) %>%
    dplyr::mutate(value = ifelse(!is.na(q), raw/q, raw)) %>%
    dplyr::left_join(lut, by = "index_name") %>% 
    dplyr::filter(year != max(year))

  indicies3 <-
    data.frame(value = post_dat[["data"]][["MR"]],
               cv.mr = post_dat[["data"]][["cv.mr"]]) %>%
    tibble::rownames_to_column(var = "year") %>%
    dplyr::mutate(year = firstyr - 1 + as.numeric(year),
                  index_name = "Mark Recapture",
                  ub = exp(log(value) + 1.96 * sqrt(log(cv.mr * cv.mr + 1))),
                  lb = exp(log(value) - 1.96 * sqrt(log(cv.mr * cv.mr + 1)))) %>%
    dplyr::left_join(lut, by = "index_name") %>% 
    dplyr::filter(year != max(year))

  post_dat[["summary"]] %>%
    as.data.frame() %>%
    dplyr::select(value = as.name("50%"), lcb = as.name("2.5%"), ucb = as.name("97.5%")) %>%
    tibble::rownames_to_column() %>%
    dplyr::filter(grepl("^InriverRun\\[\\d+\\]|S\\[\\d+\\]", rowname)) %>%
    dplyr::mutate(name = factor(stringr::str_sub(rowname, 1, stringr::str_locate(rowname, "\\[")[, 1] - 1),
                                levels = c("InriverRun", "S"),
                                labels = c("Inriver Run", "Escapement")),
                  index = as.numeric(gsub(".*\\[(\\d+)\\]", "\\1", rowname)),
                  year = (firstyr - 1 + index)) %>%
    dplyr::filter(year != max(year)) %>%
    ggplot2::ggplot(ggplot2::aes(x = year, y = value)) +
    ggplot2::geom_line() +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lcb, ymax = ucb), inherit.aes = TRUE, alpha = 0.3) +
    ggplot2::facet_grid(name ~ ., scales = "free_y", switch = "y") +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::geom_jitter(data = indicies1, ggplot2::aes(color = index_name, shape = index_name), size = 3, width = .2) +
    ggplot2::geom_jitter(data = indicies2, ggplot2::aes(color = index_name, shape = index_name), size = 3, width = .2) +
    ggplot2::geom_pointrange(data = indicies3, ggplot2::aes(ymin = lb, ymax = ub, color = "Mark Recapture", shape = "Mark Recapture"), size = 0.5) +
    ggplot2::scale_color_manual(name ="Index",
                                breaks = c("Subistance", "Dipnet",  "Gulkana air", "Gulkana tower", "Mark Recapture"),
                                values = c("Subistance" = "#e41a1c",
                                           "Dipnet" = "#377eb8",
                                           "Gulkana air" = "#FF7F00",
                                           "Gulkana tower" = "#FF7F00",
                                           "Mark Recapture" = "#4daf4a"),
                                labels = c("Subistance", "Dipnet",  "Gulkana air", "Gulkana tower", "Mark Recapture")) +
    ggplot2::scale_shape_manual(name ="Index",
                                breaks = c("Subistance", "Dipnet",  "Gulkana air", "Gulkana tower", "Mark Recapture"),
                                values = c("Subistance" = 17,
                                           "Dipnet" = 17,
                                           "Gulkana air" = 1,
                                           "Gulkana tower" = 16,
                                           "Mark Recapture" = 15),
                                labels = c("Subistance", "Dipnet",  "Gulkana air", "Gulkana tower", "Mark Recapture")) +
    #ggplot2::scale_x_continuous("Year", breaks = seq(firstyr, firstyr + post$data$Y, 4), minor_breaks = NULL) +
    ggplot2::scale_y_continuous(minor_breaks = NULL, labels = scales::comma) +
    ggplot2::theme_bw() +
    ggplot2::theme(strip.background = ggplot2::element_rect(colour="white", fill="white"), strip.placement = "outside")
}


#' OYP, ORP and/or OFP plots
#'
#' Produces a faceted plot of OYP, ORP or OFP with an overlay of the proposed goal range and a rug showing appropriately scaled upper and lower bounds of other statewide goals.
#'
#' @param profile_dat Output of the get_profile function
#' @param limit Upper bound of spawners for plot. Default (NULL) will use 2.25 times S.msy.
#' @param rug Show scaled statewide goal ranges. Defaults to TRUE.
#' @param goal_range A vector with two element c(lower_bound, upper_bound). Defaults to NA.
#' @param profiles the profiles to plot as a character vector e.g. c("OYP", "OFP").  Defaults to c("OYP", "ORP", "OFP").
#' @param percent the percent of MSY to target as a management objective.  Defaults to c("70", "80", "90").
#'
#' @return A figure
#'
#' @examples
#' plot_profile(get_profile(post), rug = FALSE, goal_range = NA, profiles = c("OYP", "OFP"))
#'
#' @export
plot_profile <- function(profile_dat, limit = NULL, rug = TRUE, goal_range = NA, profiles = c("OYP", "ORP", "OFP"), percent = c("70","80","90")){
  temp <-unlist(lapply(profiles, function(x){paste0(x, percent)}))
  profile_label <- ggplot2::as_labeller(c('OYP' = "Optimum Yield Profile",
                                          'OFP' = "Overfishing Profile",
                                          'ORP' = "Optimum Recruitment Profile"))
  S.msy50 <- median(profile_dat$S.msy)
  #rug_dat <- get_BEGbounds(S.msy50)

  if(is.null(limit)){
    xmax <- S.msy50 * 2.25
  }
  else xmax <- limit

  plot <- profile_dat %>%
    dplyr::select(s, dplyr::all_of(temp)) %>%
    dplyr::group_by(s) %>%
    dplyr::filter(s <= xmax) %>%
    dplyr::summarise(across(starts_with("O"), function(x) mean(x, na.rm = TRUE))) %>%
    tidyr::gather("key", "prob", -s, factor_key = TRUE) %>%
    dplyr::mutate(profile = factor(stringr::str_extract(key, "[A-Z]+"),
                                   levels = c("OYP", "OFP", "ORP")),
                  max_pct = stringr::str_extract(key, "[0-9]+")) %>%
    ggplot2::ggplot(ggplot2::aes(x = s, y = prob, linetype = max_pct)) +
    ggplot2::geom_line() +
    ggplot2::scale_x_continuous("Spawners", limits = c(0, xmax), labels = scales::comma) +
    ggplot2::scale_y_continuous("Probability", breaks = seq(0, 1, 0.2), limits = c(0, 1)) +
    ggplot2::scale_linetype_discrete(name = "Percent of Max.") +
    ggplot2::facet_grid(profile ~ ., labeller = profile_label) +
    ggplot2::theme_bw()

  if(rug == TRUE) {
    plot2 <- plot +
      ggplot2::geom_rug(ggplot2::aes(x = lb_Kenai), data = rug_dat, inherit.aes = FALSE, sides = "b", color = "darkgrey") +
      ggplot2::geom_rug(ggplot2::aes(x = ub_Kenai), data = rug_dat, inherit.aes = FALSE, sides = "b", color = "black")
  }
  else plot2 <- plot

  if(!anyNA(goal_range)) {
    plot2 + ggplot2::geom_rect(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
                               data.frame(xmin = goal_range[1], xmax = goal_range[2], ymin = -Inf, ymax = Inf),
                               inherit.aes = FALSE, fill = "grey", alpha = 0.2)
  }
  else plot2
}



#' State Variable Plot
#'
#' Produces a faceted plot of escapement, recruitment, total run, Ricker residuals and harvest rate plotted with 95% confidence envelopes.
#'
#' @param post_dat The SRA model jagsUI output
#' @param S_msr Logical (TRUE) indicating if S_msr shoud be included in the escapement panel.  Defaults to FALSE.
#' @param firstyr The first year of data collection (Defaults to 1980 for Copper River Chinook)
#'
#' @return A figure
#'
#' @examples
#' plot_state(post, TRUE)
#'
#' @export
plot_state <- function(post_dat, S_msr = FALSE, firstyr = 1980){

  msy50 <-
    post_dat[["summary"]][, "50%"] %>%
    as.data.frame() %>%
    tibble::rownames_to_column() %>%
    setNames(c("rowname", "median")) %>%
    dplyr::filter(grepl(paste0("S.msy$"), rowname)) %>% #"msy"
    dplyr::mutate(name = factor(stringr::str_sub(rowname, stringr::str_locate(rowname, ".")),
                                levels = c("S", "U"),
                                labels = c("Escapement", "Harvest Rate")))

  msr50 <-
    post_dat[["summary"]][, "50%"] %>%
    as.data.frame() %>%
    tibble::rownames_to_column() %>%
    setNames(c("rowname", "median")) %>%
    dplyr::filter(grepl(paste0("beta"), rowname)) %>% #|lnalpha.c
    dplyr::mutate(msr = ifelse(rowname == paste0("beta"), 1 / median, 1-1/exp(median)),
                  name = factor(c("S"), #, "U"
                                levels = c("S"), #, "U"
                                labels = c("Escapement"))) #, "Harvest Rate"

plot <-
  post_dat[["summary"]][, c("2.5%", "50%", "97.5%")] %>%
    as.data.frame() %>%
    tibble::rownames_to_column() %>%
    dplyr::rename(lcb = "2.5%", median = "50%", ucb = "97.5%") %>%
    dplyr::filter(grepl(paste0("^R\\[\\d+\\]|S\\[\\d+\\]|N\\[\\d+\\]|log.resid.vec\\[\\d+\\]"), rowname)) %>% #|mu.H\\[\\d+\\]
    dplyr::mutate(name = factor(gsub("(.*)\\[\\d+\\]", "\\1", rowname),
                                levels = c("S", "N", "R", "log.resid.vec"), #"mu.H", 
                                labels = c("Escapement", "Total Run", "Recruitment", "Ricker Residuals")), #"Harvest Rate", 
                  index = as.numeric(gsub(".*\\[(\\d+)]", "\\1", rowname)),
                  year = (name != c("Recruitment")) * (firstyr - 1 + index) +
                    (name == "Recruitment") * (firstyr - 1 - post_dat$data$a.max + index)) %>%
    dplyr::filter(year >= firstyr - 1) %>%
    dplyr::mutate(median = ifelse(name %in% c("Recruitment", "Ricker Residuals") & year == max(year) - post_dat$data$a.min, NA, median),
                  lcb = ifelse(name %in% c("Recruitment", "Ricker Residuals") & year == max(year) - post_dat$data$a.min, NA, lcb),
                  ucb = ifelse(name %in% c("Recruitment", "Ricker Residuals") & year == max(year) - post_dat$data$a.min, NA, ucb)) %>%
    dplyr::filter(year != max(year)) %>%
    ggplot2::ggplot(ggplot2::aes(x = year, y = median)) +
    ggplot2::geom_line() +
    ggplot2::geom_point() +
    ggplot2::geom_ribbon(ggplot2::aes(ymin = lcb, ymax = ucb), inherit.aes = TRUE, alpha = 0.3) +
    ggplot2::facet_grid(name ~ ., scales = "free_y", switch = "y") +
    ggplot2::labs(x = NULL, y = NULL) +
    ggplot2::scale_x_continuous("Year", breaks = seq(firstyr, firstyr + post$data$Y, 4), minor_breaks = NULL)  +
    ggplot2::scale_y_continuous(minor_breaks = NULL, labels = scales::comma)  +
    ggplot2::geom_hline(data = msy50, ggplot2::aes(yintercept = median), color = "red", linetype = 2) +
    ggplot2::geom_hline(ggplot2::aes(yintercept = 0), color = "black", linetype = 1) +
    ggplot2::theme_bw() +
    ggplot2::theme(strip.background = ggplot2::element_rect(colour="white", fill="white"), strip.placement = "outside")

if(S_msr == TRUE) {plot <- plot +     ggplot2::geom_hline(data = msr50, ggplot2::aes(yintercept = msr), color = "red", linetype = 5)}

plot
}

#' Plot of escapement vrs. proposed goals
#'
#' Produces a faceted plot of model estimated escapement with 95% CI error bars overlain by proposed goal ranges for each run.
#'
#' @param #post The SRA model jagsUI output
#' @param goal_range A vector with two elements c(lower_bound, upper_bound) providing upper and lower bounds for the goal
#' @param firstyr The first year of data collection (Defaults to 1980 for Copper River Chinook)
#'
#' @return A figure
#'
#' @examples
#' plot_Swgoals(post, c(2800, 5600))
#'
#' @export

plot_Swgoals <- function(post_dat, goal_range, firstyr = 1980){
  dat_rect <- data.frame(lb = goal_range[1],
                         ub = goal_range[2])

    post_dat[["summary"]] %>%
    as.data.frame() %>%
    tibble::rownames_to_column() %>%
    dplyr::filter(grepl("^S\\[\\d+\\]", rowname)) %>%
    dplyr::select(rowname, Escapement = as.name("50%"), lb = as.name("2.5%"), ub = as.name("97.5%")) %>%
    dplyr::mutate(year = as.numeric(gsub("^S\\[(\\d+)\\]", "\\1", rowname)) + firstyr - 1) %>%
    dplyr::filter(year != max(year)) %>%
    ggplot2::ggplot(ggplot2::aes(x = year, y = Escapement)) +
    ggplot2::geom_line() +
    ggplot2::geom_pointrange(ggplot2::aes(ymin = lb, ymax = ub), linetype = 2) +
    ggplot2::geom_rect(data = dat_rect, ggplot2::aes(x = NULL, y = NULL, xmin = -Inf, xmax = Inf, ymin = lb, ymax = ub), fill = "red", alpha = 0.2) +
    ggplot2::scale_x_continuous("Year", breaks = seq(firstyr, firstyr + post$data$Y, 4), minor_breaks = NULL) +
    ggplot2::scale_y_continuous(minor_breaks = NULL, labels = scales::comma) +
    ggplot2::theme_bw()
}


#' # Expected Sustained Yeild Plot -------------------------------------------
#' # LFW - Changed significantly, needs to be checked. Modified the get_profile function to also keep the SY variable. 
#' #Calculated the 25 and 75 quantiles within get_profile function. Kept the mutate function here. 
#' # plot_profile() also uses the get_profile() function and should remain unaffected by the changes. 
#' # Also added in S.msy to the get_profile() function so rug_data can call the exact S.msy() instead of approximation
#' #' #' Expected sustained yield plot
#' #' #'
#' #' #' Expected sustained yield plot with 50 percent confidence ribbon
#' #' #'
#' #' #' @param profile_dat Output of the profile data function
#' #' #' @param limit Upper bounds for plot c(xmax, ymax). Default (NULL) will pick bounds from the data.
#' #' #' @param rug Show scaled statewide goal ranges. Defaults to TRUE.
#' #' #' @param goal_range A vector with two element c(lower_bound, upper_bound). Defaults to NA.
#' #' #'
#' #' #' @return A figure
#' #' #'
#' #' #' @examples
#' #' #' plot_ey(get_profile(post, 1))
#' #' #' profiles <- lapply(1:2, get_profile, post_dat = post)
#' #' #' lapply(profiles, plot_ey)
#' #' #'
#' #' #' @export
#' plot_ey <- function(profile_dat, limit = NULL, rug = TRUE, goal_range = NA){
#'   rug_dat <- get_BEGbounds(median(profile_dat$S.msy))
#' 
#' 
#'   plot_dat <- profile_dat %>%
#'     dplyr::mutate(p25.SY = ifelse(p25.SY < 0, ifelse(p75.SY >= 0, 0, NA), p25.SY),
#'                   p75.SY = ifelse(p75.SY < 0, NA, p75.SY)) %>%
#'     tidyr::gather(Productivity, SY, median.SY)
#' 
#'   if(is.null(limit)){
#'     ymax <- max(plot_dat$p75.SY) * 1.05
#'     xmax <- plot_dat$s[which(is.na(plot_dat$p75.SY))[1]]
#'     if(is.na(xmax))
#'       stop("Error: profile does not extend to escapements with zero yield, use a larger s_ub in get_profile()")
#'   }
#'   else {xmax <- limit[1]; ymax <- limit[2]}
#' 
#'   plot <-
#'     ggplot2::ggplot(plot_dat, ggplot2::aes(x = s, y = SY, color = Productivity)) +
#'     ggplot2::geom_line() +
#'     ggplot2::geom_ribbon(ggplot2::aes(x = s, ymin = p25.SY, ymax = p75.SY), inherit.aes = FALSE, alpha = 0.1) +
#'     ggplot2::scale_x_continuous("Spawners", labels = scales::comma) +
#'     ggplot2::scale_y_continuous("Expected Yield", labels = scales::comma) +
#'     ggplot2::coord_cartesian(xlim = c(0, xmax), ylim = c(0, ymax)) +
#'     ggplot2::scale_color_manual(name = "Productivity (needs adjusting)", labels = "YYYY-YYYY broods", values = "black") +
#'     ggplot2::theme_bw()
#' 
#'   if(rug == TRUE) {
#'     plot2 <- plot +
#'       ggplot2::geom_rug(ggplot2::aes(x = lb_Kenai), data = rug_dat, inherit.aes = FALSE, sides = "b", color = "darkgrey") +
#'       ggplot2::geom_rug(ggplot2::aes(x = ub_Kenai), data = rug_dat, inherit.aes = FALSE, sides = "b", color = "black")
#'   }
#'   else plot2 <- plot
#' 
#'   if(!anyNA(goal_range)) {
#'     plot2 + ggplot2::geom_rect(ggplot2::aes(xmin = xmin, xmax = xmax, ymin = ymin, ymax = ymax),
#'                                data.frame(xmin = goal_range[1], xmax = goal_range[2], ymin = -Inf, ymax = Inf),
#'                                inherit.aes = FALSE, fill = "red", alpha = 0.2)
#'   }
#'   else plot2
#' 
#' }


#' Horsetail plot of plausible spawn-recruit relationships
#'
#' Produces a horsetail plot of the median Spawn-Recruit relationship.  Plot also shows 40 plausible Spawn-Recruit relationships in the background and Spawner and Recruit estimates with associated 90% CIs.
#'
#' @param post_dat SRA model jagsUI output
#' @param firstyr The first year of data collection (Defaults to 1980 for Copper River Chinook)
#'
#' @return A figure
#'
#' @examples
#' plot_horse(post)
#'
#' @export
plot_horse <- function(post_dat, firstyr = 1980){
  coeflines <-
    data.frame(beta = post_dat$sims.list[["beta"]], lnalpha = post_dat$sims.list[["lnalpha"]]) %>%
    dplyr::sample_n(40) %>%
    as.matrix() %>%
    plyr::alply(1, function(coef) {ggplot2::stat_function(fun=function(x){x * exp(coef[2] - coef[1] * x)}, colour="grey", alpha = 0.5,inherit.aes = FALSE)})

  param_50 <-
    post_dat[["summary"]][c("beta", "lnalpha"), "50%", drop = FALSE] %>%
    as.data.frame() %>%
    tibble::rownames_to_column()

  temp <-
    post_dat[["summary"]][ , c("2.5%", "50%", "97.5%"), drop = FALSE] %>%
    as.data.frame() %>%
    tibble::rownames_to_column() %>%
    dplyr::rename(lb = "2.5%", median = "50%", ub = "97.5%") %>%
    dplyr::filter(grepl(paste0("^R\\[\\d+\\]|^S\\[\\d+\\]"), rowname)) %>%
    dplyr::mutate(name = stringr::str_sub(rowname, 1, stringr::str_locate(rowname, "\\[")[, 1] - 1),
                  index = as.numeric(gsub(".\\[(\\d+)\\]", "\\1", rowname)),
                  year = (name == "S") * ((firstyr - 1) + index) + (name == "R") * ((firstyr - 1) - post_dat$data$a.max + index))

  v_dat <-  temp %>% dplyr::filter(name == "R") %>% dplyr::select(vlb = lb, vub = ub, year)
  h_dat <-  temp %>% dplyr::filter(name == "S") %>% dplyr::select(hlb = lb, hub = ub, year)

  text_dat <-  temp %>%
    dplyr::select(median, name, year) %>%
    tidyr::spread(name, median) %>%
    dplyr::filter(!is.na(R) & ! is.na(S)) %>%
    dplyr::inner_join(v_dat, by = "year") %>%
    dplyr::inner_join(h_dat, by = "year")

  upperv <- max(text_dat$vub, text_dat$R)
  upperh <- max(text_dat$hub, text_dat$S)

  ggplot2::ggplot(text_dat, ggplot2::aes(x = S, y = R, label = year, ymin = vlb, ymax = vub, xmin = hlb, xmax = hub)) +
    ggplot2::geom_text() +
    ggplot2::geom_errorbar(linetype = 2) +
    ggplot2::geom_errorbarh(linetype = 2) +
    ggplot2::stat_function(fun=function(x){x * exp(param_50[2, 2] - param_50[1, 2] * x)}, linewidth = 2, linetype = 2,inherit.aes = FALSE) +
    coeflines +
    ggplot2::scale_x_continuous("Spawners", limits = c(0, NA), minor_breaks = NULL, labels = scales::comma) +
    ggplot2::scale_y_continuous("Recruits", minor_breaks = NULL, labels = scales::comma) +
    ggplot2::coord_cartesian(xlim = c(0, upperh), ylim = c(0, upperv)) +
    ggplot2::geom_abline(slope = 1, linewidth = 1) +
    ggplot2::theme_bw() +
    ggplot2::theme(strip.background = ggplot2::element_rect(colour="white", fill="white"))
}