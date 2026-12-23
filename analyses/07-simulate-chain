#' goal: simulate transmission chains from a cluster of infections
#' 
#' task: 
#' - identify how the input changes running step by step

library(epicontacts)
library(fitdistrplus)
library(epichains)
library(tidyverse)

mers_set <- outbreaks::mers_korea_2015

mers_set

# contact data
# transmission events
# with a direction
# from infector 
# to infectee
head(mers_set$contacts)

# estimate parameters from offspring distribution ------------------------

fit_estimates <- epicontacts::make_epicontacts(
  linelist = mers_set$linelist,
  contacts = mers_set$contacts,
  directed = TRUE
) %>%
  # epicontacts::vis_epicontacts()
  # outgoing edges emanating
  # from node
  epicontacts::get_degree(
    type = "out",
    only_linelist = TRUE
  ) %>% 
  # plot: 
  # distribution of secondary cases
  # hist(breaks= 40)
  # fitted: offspring distribution
  fitdistrplus::fitdist(distr = "nbinom")

# we fit distributions
# to make inferences from them

# from (individual-level) reproduction number
# we fit a negative binomial to 
# describe the offspring distribution 
# with parameters:
# mean = R = (population) reproduction number
# size = k = dispersion parameter

# connect parameters to simulate transmission chains ---------------------

# access discrete generation time approximation --------------------------

#rnbinom
mers_serial_interval <- epiparameter::epiparameter_db(
  disease = "mers",
  epi_name = "serial",
  single_epiparameter = TRUE
) %>% 
  epiparameter::discretise()

# simulate transmission chains -------------------------------------------

mers_chains <- epichains::simulate_chains(
  n_chains = 1000,
  statistic = "size",
  offspring_dist = rnbinom,
  mu = fit_estimates$estimate["mu"],
  size = fit_estimates$estimate["size"],
  generation_time = as.function(mers_serial_interval, func_type = "generate")
)

summary(mers_chains)
# aggregate(mers_chains,by = "time") %>% plot()
# aggregate(mers_chains,by = "generation") %>% plot()
