### Copper River Forecast 2026
### Data from 1980 - 2024
### Updated by Adam Reimer 12/26/2024
### Updated by Allison Matter 01/08/2026
test<-1+1

# Required packages ----
packs <- c("jagsUI", "tidyverse")
lapply(packs, require, character.only = TRUE)

# Source files for plotting and tables
source("table.R")
source("get.R")
source("internal.R")
source("plot.R")

# read in functions
function_files <- list.files(path=".\\functions")
lapply(function_files, function(x) source(paste0(".\\functions\\", x)))

# options(digits = 8)        ## set output digits
# options(scipen = 5)        ## reduce scientific notation
# >>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>>

# Read and prep data ---- 
cleandat80_25 <- readRDS(file = "cleandat80-25.rds")

# Add row for year 2025
colnames(cleandat80_25)
cleandat80_25 <- 
  rbind(cleandat80_25, 
        c(cyear = 2026,
          q4 = NA, q5 = NA, q6 = NA, q7 = NA,
          n.aga.model = 1,
          Hhat.below.all = 1, 
          Hhat.above = 1,
          miles.lake = NA,
          prop_PUchin = NA,
          prop_SUBchin = NA,
          MR = NA,
          cv.mr = NA,
          count.copper = NA,
          N.copper = NA,
          prop.copper = NA,
          gka.air = NA, 
          gka.tower = NA))

# Bundle data to be passed to JAGS  ----                      
# read directly from clean data. This was 2 steps previously but I'm not sure why. 
# Might be used later but I think we can do that in a way that is less prone to break.
# assumed data (cv.Hb, cv.Ha, and some cv.mr, N.Copper, and n.ages) written in here directly
q = as.matrix(cleandat80_25[, c("q4", "q5", "q6", "q7")])
x = round(q * cleandat80_25$n.age * 0.1)
dat <- list(Y = length(cleandat80_25$cyear), 
            A = dim(x)[2], 
            a.min = min(as.numeric(gsub("(\\w)(\\d)", "\\2", colnames(x)))), 
            a.max = max(as.numeric(gsub("(\\w)(\\d)", "\\2", colnames(x)))),
            x = x, 
            n.a = ifelse(is.na(rowSums(x)), 1, rowSums(x)), 
            Hhat.below.all = cleandat80_25$Hhat.below.all, 
            cv.Hb = rep(0.05, length(cleandat80_25$cyear)),
            Hhat.above = cleandat80_25$Hhat.above, 
            cv.Ha = rep(0.1, length(cleandat80_25$cyear)),
            MR = cleandat80_25$MR, 
            cv.mr = ifelse(is.na(cleandat80_25$cv.mr), 0.1, cleandat80_25$cv.mr),
            count.copper = cleandat80_25$count.copper, 
            N.copper = ifelse(is.na(cleandat80_25$N.copper), 950, cleandat80_25$N.copper),  
            prop.copper = cleandat80_25$prop.copper,
            dnas = cleandat80_25$miles.lake * cleandat80_25$prop_PUchin, # dnas for dip net apportioned sonar
            subas = cleandat80_25$miles.lake * cleandat80_25$prop_SUBchin, # subas for dip net apportioned sonar
            gka.air = cleandat80_25$gka.air, 
            gka.tower = cleandat80_25$gka.tower
)

# function to produce random inits 
get_inits <- function(){
  list(
    Dscale = runif(1, 0.1, 0.5),
    beta = rlnorm(1, log(3.2e-5), 0.4),
    lnalpha = rlnorm(2, 1.6, 0.4),
    log.resid.0 = rnorm(1, 0, 1),
    mean.log.R = rnorm(1, 11.3, 0.5),
    phi = runif(1, 0.25, 0.75),
    tau.R = runif(1, 1, 25),
    tau.white = runif(1, 1, 25),
    ML1 = c(runif(dim(x)[2] - 1, -1, 1), NA),
    ML2 = c(runif(dim(x)[2] - 1, -0.1, 0.1), NA)
  )
}

# Define the parameters (nodes) of interest ---- 
# 3 management regimes for dip net fishery - 1980-1999; 2000-2008; 2009-2024
parameters <- c(
  'beta', 'sigma.white', 'sigma.R0',
  'lnalpha', 'lnalpha.c', 'alpha', 'lnalpha.vec', 
  'phi', 'log.resid.0', 'log.resid.vec',
  'S.eq', 'S.max', 'S.msy', 'U.msy',
  'pi.y', 'D.sum', 'D.scale', 'MLD1', 'MLD2',
  'mu', 'mu.Hbelow', 'mu.Habove',
  'S', 'N', 'R', 'InriverRun',
  'H.below', 'H.above', 'mean.log.R',
  'p', 'q', 'N.ta', 'prop.copper',
  'q.dnas1', 'sigma.dnas1', 'q.dnas2', 'q.dnas3', 'q.subas', 'sigma.subas',
  'q.tower', 'sigma.tower', 'q.air', 'sigma.air',
  'lnalpha.recent', 'lnalpha.c.recent', 'S.msy.recent', 'U.msy.recent',
  'S.eq.recent', 'B1', 'B2',
  'c_d'
)

# Run JAGS ----
 post <- jags(data = dat,
              parameters.to.save = parameters,
              inits = get_inits,
              model.file = "CopperChin_Dec2026_regime_model.txt",
              n.chains = 3,
              n.iter = 1e4,
              n.burnin = 5e3,
              n.thin = 10,
              parallel = TRUE,
             store.data = TRUE
  )

# Update to 1e6 iterations
post <- update(post, n.iter = 1e6, n.thin = 1500)
saveRDS(post, "post.rds")

# # Update to 2e6 iterations
post_2 <- update(post, n.iter = 2e6, n.thin = 1500) #MLD1 gets stuck
saveRDS(post_2, "post_2.rds")

# Read in old post
 post <- readRDS("post.rds")

# Check Convergence ------------------------------------------------------
rhat <- get_Rhat(post, 1.01)
rhat
#parsing error so I had to write this out adding '' around each set of indices.
#have not seen this error before and I'm not sure why it occurred.
lapply(rownames(rhat[[1]]), function(y){
       jagsUI::traceplot(post, 
                         parameters = gsub("(.*)\\[(\\d+.\\d)\\]", "\\1[\'\\2\']", x =y))
})


# View results ------------------------------------------------------------
# Parameter table 
table_params(post)

# Plot fit
plot_fit(post)

# horse plot
plot_horse(post)

# age plot
plot_age(post)

# brood table
table_brood(post)

# State table
table_state(post)

# State plot
plot_state(post)

# Escapement vrs. current goal range
plot_Swgoals(post, goal_range = c(21000,31000))

# OYP
profile <- get_profile(post)
plot_profile(profile, rug = FALSE, goal_range = c(21000,31000), percent = "90")

# Forecast
# set up to paste into the excel workbook they use
trs <- quantile(post$sims.list$N[, post$data$Y], 
                c(0.025, 0.05, 0.10, 0.25, 0.5, 0.75, 0.9, 0.95, 0.975))
trs <- as.matrix(trs)
trs <- t(trs)
trs <- round(trs)
write.table(trs, 'clipboard', sep = '\t', row.names = FALSE, col.names = FALSE)

# Compare the 80 on and 99 on models
# Warning the last point show in each time series has no associated data (i.e. it is the forecast)
# and assumes 0 harvest wrt escapement
full <- post[["summary"]][, c("2.5%", "50%", "97.5%")] %>%
  as.data.frame() %>%
  tibble::rownames_to_column() %>%
  dplyr::rename(lcb = "2.5%", median = "50%", ucb = "97.5%") %>%
  dplyr::filter(grepl(paste0("^R\\[\\d+\\]|S\\[\\d+\\]|N\\[\\d+\\]|log.resid.vec\\[\\d+\\]"), rowname)) %>% #|mu.H\\[\\d+\\]
  dplyr::mutate(name = factor(gsub("(.*)\\[\\d+\\]", "\\1", rowname),
                              levels = c("S", "N", "R", "log.resid.vec"), #"mu.H", 
                              labels = c("Escapement", "Total Run", "Recruitment", "Ricker Residuals")), #"Harvest Rate", 
                index = as.numeric(gsub(".*\\[(\\d+)]", "\\1", rowname)),
                year = (name != c("Recruitment")) * (1980 - 1 + index) +
                  (name == "Recruitment") * (1980 - 1 - post$data$a.max + index)) %>%
  dplyr::filter(year >= 1980 - 1) %>%
  dplyr::mutate(model = "1980-on")

post99 <- readRDS("post99.rds")
reduced <- post99[["summary"]][, c("2.5%", "50%", "97.5%")] %>%
  as.data.frame() %>%
  tibble::rownames_to_column() %>%
  dplyr::rename(lcb = "2.5%", median = "50%", ucb = "97.5%") %>%
  dplyr::filter(grepl(paste0("^R\\[\\d+\\]|S\\[\\d+\\]|N\\[\\d+\\]|log.resid.vec\\[\\d+\\]"), rowname)) %>% #|mu.H\\[\\d+\\]
  dplyr::mutate(name = factor(gsub("(.*)\\[\\d+\\]", "\\1", rowname),
                              levels = c("S", "N", "R", "log.resid.vec"), #"mu.H", 
                              labels = c("Escapement", "Total Run", "Recruitment", "Ricker Residuals")), #"Harvest Rate", 
                index = as.numeric(gsub(".*\\[(\\d+)]", "\\1", rowname)),
                year = (name != c("Recruitment")) * (1999 - 1 + index) +
                  (name == "Recruitment") * (1999 - 1 - post99$data$a.max + index)) %>%
  dplyr::filter(year >= 1999 - 1) %>%
  dplyr::mutate(model = "1999-on")

rbind(full, reduced) %>%
  ggplot2::ggplot(ggplot2::aes(x = year, y = median, color = model)) +
  ggplot2::geom_line() +
  ggplot2::geom_point() +
  ggplot2::geom_ribbon(ggplot2::aes(ymin = lcb, ymax = ucb), inherit.aes = TRUE, alpha = 0.3) +
  ggplot2::facet_grid(name ~ ., scales = "free_y", switch = "y") +
  ggplot2::labs(x = NULL, y = NULL) +
  ggplot2::scale_x_continuous("Year", breaks = seq(1980, 1980 + post$data$Y, 4), minor_breaks = NULL)  +
  ggplot2::scale_y_continuous(minor_breaks = NULL, labels = scales::comma)  +
  ggplot2::geom_hline(ggplot2::aes(yintercept = 0), color = "black", linetype = 1) +
  ggplot2::theme_bw() +
  ggplot2::theme(strip.background = ggplot2::element_rect(colour="white", fill="white"), strip.placement = "outside")



#----------------------Tables for Hamachan-----------------------#



capture.output(
  table_params(post),
  file = "parameter_estimates_80on.txt")

capture.output(
  table_brood(post),
  file = "brood_estimates_80on.txt")

capture.output(
  table_state(post),
  file = "state_estimates_80on.txt")



