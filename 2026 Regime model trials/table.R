#' Produces a table of total run by age along with cv's.
#'
#' @param post_dat The SRA model JagsUI output
#' @param firstyr The first year of data collection (Defaults to 1980 for Copper River Chinook)
#'
#' @return A table
#'
#' @examples
#' table_age(post, "N.ta")
#'
#' @export
table_age <- function(post_dat, node = "N.ta", firstyr = 1980){
  stopifnot(node %in% c("p", "q", "N.ta"))

  temp <-
    post_dat[["summary"]] %>%
    as.data.frame() %>%
    tibble::rownames_to_column() %>%
    dplyr::filter(grepl(paste0("^", node, "\\[\\d+,\\d\\]"), rowname)) %>%
    dplyr::select(rowname = "rowname", median = "50%", sd = "sd") %>%
    dplyr::mutate(age_n = post_dat$data$a.min - 1 + as.numeric(gsub(paste0("^", node, "\\[\\d+,(\\d)\\]"), "\\1", rowname)),
                  year_id = as.numeric(gsub(paste0("^", node, "\\[(\\d+),\\d\\]"), "\\1", rowname)),
                  year = if(node == "p"){firstyr - 1 - post_dat$data$a.max + year_id} else{firstyr - 1 + year_id},
                  age_c = paste0("age-", age_n),
                  cv = sd / median,
                  print = paste0(digits(median), " (", trimws(digits(if(node == "N.ta") cv else sd)), ")")) %>%
    dplyr::select(year, age_c, print) %>%
    tidyr::pivot_wider(names_from = age_c, values_from = print) %>%
    filter(year != max(year))

  colnames(temp) <- c(if(node == "p") "Brood Year" else("Calendar Year"),
                      paste0(c("Age-3 (", "Age-4 (", "Age-5 (", "Age-6 ("), if(node == "N.ta") "CV)" else("sd)")))

  knitr::kable(temp, escape = FALSE, align = "r")
}


#' Brood table
#'
#' Produces an brood tables based on the posterior means form the state space model.  Most of the table functions in this package are intended
#'  for output into word via markdown.  This one produces a tibble object that can be output to excel using WriteXLS::WriteXLS.
#'
#' @param post_dat The SRA model jagsUI output
#' @param firstyr The first year of data collection (Defaults to 1980 for Copper River Chinook)
#'
#' @return A tibble
#'
#' @examples
#' table_brood(post_dat)
#'
#' @export
table_brood <- function(post_dat, firstyr = 1980){
  N_ta <-
    post_dat[["summary"]] %>%
    as.data.frame() %>%
    tibble::rownames_to_column() %>%
    dplyr::filter(grepl(paste0("^N.ta\\[\\d+,\\d\\]"), rowname)) %>%
    dplyr::select(rowname = "rowname", median = "50%") %>%
    dplyr::mutate(age_n = post_dat$data$a.min - 1 + as.numeric(gsub("N.ta\\[\\d+,(\\d)\\]", "\\1", rowname)),
                  year = (firstyr - 1) + as.numeric(gsub("N.ta\\[(\\d+),\\d\\]", "\\1", rowname)) - age_n,
                  age_c = paste0("age-", age_n)) %>%
    dplyr::mutate(median = ifelse(year == max(year) - (age_n - post_dat$data$a.min), NA, median)) %>% #set forecast N.ta's to NA
    dplyr::select(year, age_c, median) %>%
    tidyr::pivot_wider(names_from = age_c, values_from = median)

  post_dat[["summary"]] %>%
    as.data.frame() %>%
    tibble::rownames_to_column() %>%
    dplyr::filter(grepl(paste0("^S\\[\\d+|^R\\[\\d+"), rowname)) %>%
    dplyr::select(rowname = "rowname", median = "50%") %>%
    dplyr::mutate(name = stringr::str_sub(rowname, 1, stringr::str_locate(rowname, "\\[")[, 1] - 1),
                  index = as.numeric(gsub(".\\[(\\d+)\\]", "\\1", rowname)),
                  year = (name == "S") * ((firstyr - 1) + index) + (name == "R") * ((firstyr - 1) - post_dat$data$a.max + index)) %>%
    dplyr::select(year, median, name) %>%
    tidyr::spread(name, median) %>%
    dplyr::select(year, S, R) %>%
    dplyr::full_join(N_ta, by = "year") %>%
    dplyr::mutate_all(as.integer) %>%
    dplyr::mutate(R = ifelse(year == max(year) - post_dat$data$a.min, NA, R)) %>% #Set forecast R to NA
    dplyr::filter(year != max(year)) #Remove forecast year
}

#' Table of SR analysis paramerater estimates
#'
#' Produces a table of paramerater estimates for the SRA.
#'
#' @param post_dat The SRA model jagsUI output
#' @param error The variability parameter to tabulate. "CI" for a 90 percent credibility interval or "CV" for coefficient of variation.
#'
#' @return A table
#'
#' @examples
#' table_params(get_summary(post))
#'
#' @export
table_params <- function(post_dat, error = "CI"){
  stopifnot(error %in% c("CI", "CV"))
  
  lut <- data.frame(rowname = c("lnalpha",
                                "alpha",
                                "beta",
                                "phi",
                                "sigma.white",
                                "S.max",
                                "S.eq",
                                "S.msy",
                                "U.msy",
                                "q.dnas1",
                                "q.dnas2",
                                "q.dnas3",
                                "q.subas",
                                "q.tower",
                                "q.air",
                                "sigma.dnas1",
                                "sigma.subas",
                                "sigma.tower",
                                "sigma.air"),
                    # 3 management regimes for dip net fishery - 1980-1999; 2000-2008; 2009-2024
                    Parameter = factor(
                                  c("ln($\\alpha$)",
                                  "$\\alpha$",
                                  "$\\beta$",
                                  "$\\phi$",
                                  "$\\sigma_{w}$",
                                  "$S_{MSR}$",
                                  "$S_{EQ}$",
                                  "$S_{MSY}$",
                                  "$U_{MSY}$",
                                  "$q_{dipnet80-99}$",
                                  "$q_{dipnet00-08}$",
                                  "$q_{dipnet09-24}$",
                                  "$q_{subsistence}$",
                                  "$q_{tower}$",
                                  "$q_{air}$",
                                  "$\\sigma_{dipnet}$",
                                  "$\\sigma_{subsistence}$",
                                  "$\\sigma_{tower}$",
                                  "$\\sigma_{air}$"),
                                  levels = c("ln($\\alpha$)", 
                                             "$\\alpha$", 
                                             "$\\beta$", 
                                             "$\\phi$", 
                                             "$\\sigma_{w}$",
                                             "$S_{MSR}$", 
                                             "$S_{EQ}$", 
                                             "$S_{MSY}$", 
                                             "$U_{MSY}$",
                                             "$q_{dipnet80-99}$",
                                             "$q_{dipnet00-08}$",
                                             "$q_{dipnet09-24}$",
                                             "$q_{subsistence}$",
                                             "$q_{tower}$",
                                             "$q_{air}$",
                                             "$\\sigma_{dipnet}$",
                                             "$\\sigma_{subsistence}$",
                                             "$\\sigma_{tower}$",
                                             "$\\sigma_{air}$")),
                    stringsAsFactors = FALSE)
  
  temp <-
    post_dat[["summary"]][, c("50%", "sd", "2.5%", "97.5%")]  %>% 
      as.data.frame() %>%
      tibble::rownames_to_column() %>%
      dplyr::right_join(lut, by = "rowname") %>%
      dplyr::rename(median = "50%", q02.5 = "2.5%", q97.5 = "97.5%") %>%
      dplyr::mutate(cv = ifelse(grepl("^S.", rowname),
                                sqrt(exp(((log(q97.5)-log(abs(q02.5)))/1.645/2)^2)-1), #Geometric CV for lognormals, abs(q02.5) to suppresses NaN warning on phi
                                sd / abs(median))) %>%
      dplyr::mutate_at(c("median", "q02.5", "q97.5", "cv"), digits) %>%
      dplyr::mutate(print1 = paste0(median, " (", trimws(q02.5), " - ", trimws(q97.5), ")"),
                    print2 = paste0(median, " (", trimws(cv), ")"))
    
  if(error == "CI"){
    table <- 
      temp %>%
      dplyr::select(Parameter, print1)
    
    colnames(table)  <- c("Parameter", "Median (95% CI)")
  } else{
    table <- 
      temp %>%
      dplyr::select(Parameter, print2)
    
    colnames(table)  <- c("Parameter", "Median (CV)")
  }
  
  knitr::kable(table, align = "r", escape = FALSE)
}

#' State Variable Table
#'
#' Produces a table of escapement, recruitment, total run, and inriver run along with cv's.
#'
#' @param post_dat The SRA model jagsUI output
#' @param firstyr The first year of data collection (Defaults to 1980 for Copper River Chinook)
#'
#' @return A table
#'
#' @examples
#' table_state(post)
#'
#' @export
table_state <- function(post_dat, firstyr = 1980){
  temp <-
  post_dat[["summary"]][, c("50%", "mean", "sd")] %>%
    as.data.frame() %>%
    tibble::rownames_to_column() %>%
    dplyr::rename(median = "50%") %>%
    dplyr::filter(grepl(paste0("^R\\[\\d+|S\\[\\d+|N\\[\\d+|InriverRun\\[\\d+"), rowname)) %>%
    dplyr::mutate(name = gsub("(.*)\\[\\d+\\]", "\\1", rowname),
                  index = as.numeric(gsub(".*\\[(\\d+)\\]", "\\1", rowname)),
                  year = (name != c("R")) * (firstyr - 1 + index) + (name == "R") * (firstyr - 1 - post_dat$data$a.max + index),
                  cv = sd/mean,
                  print = paste0(format(as.integer(median), big.mark = ","), " (", format(round(cv, 2), nsmall = 2), ")")) %>%
    dplyr::select(year, print, name) %>%
    tidyr::spread(name, print) %>%
    dplyr::select(year, N, InriverRun, S, R) %>%
    dplyr::mutate(R = ifelse(year == max(year) - post_dat$data$a.min, NA, R)) %>% #Set forecast R to NA
    dplyr::rowwise() %>%
    dplyr::mutate_all(nareplace) %>%
    as.data.frame() %>%
    filter(year != max(year)) # delete forecast N, IR, and S

  colnames(temp)  <- c(year = "Year", 
                       N = "Total Run (CV)", 
                       InriverRun = "Inriver Run (CV)", 
                       S = "Escapement (CV)", 
                       R = "Recruitment (CV)")

  knitr::kable(temp, align = "r", escape = FALSE)
}
