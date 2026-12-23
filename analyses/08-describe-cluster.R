#' goal: describe a cluster of infections
#' 
#' task: 
#' - describe the serial interval distribution
#' - describe the offspring distribution
#' - identify how the input changes running step by step

library(epicontacts)
library(fitdistrplus)
library(tidyverse)

mers_set <- outbreaks::mers_korea_2015

mers_set

# contact data
# transmission events
# with a direction
# from infector 
# to infectee
head(mers_set$contacts)


# visualize transmission network ------------------------------------------

epiobject <- epicontacts::make_epicontacts(
  linelist = mers_set$linelist,
  contacts = mers_set$contacts,
  directed = TRUE
)

epiobject %>%
  epicontacts::vis_epicontacts()


# describe serial interval ------------------------------------------------

# compute pairwise differences in symptom onset dates
epiobject |> 
  epicontacts::get_pairwise(attribute = "dt_onset") |> 
  #summary()
  hist(breaks = 5)
  # fitted: serial interval distribution
  #fitdistrplus::fitdist(distr = "gamma")

# describe offspring distribution -----------------------------------------

epiobject %>%
  # outgoing edges emanating
  # from node
  epicontacts::get_degree(
    type = "out",
    only_linelist = TRUE
  ) %>% 
  # plot: 
  # distribution of secondary cases
  hist(breaks= 40)
  # fitted: offspring distribution
  #fitdistrplus::fitdist(distr = "nbinom")

# we fit distributions
# to make inferences from them

# from serial interval
# we fit a Gamma distribution to 
# describe the generation time distribution 
# with parameters:
# - shape
# - scale

# from (individual-level) reproduction number
# we fit a Negative Binomial distribution to 
# describe the offspring distribution 
# with parameters:
# mean = R = (population) reproduction number
# size = k = dispersion parameter

# simulate transmission chains -------------------------------------------

#' after reviewing statistics and probability
#' you will use {epichains} to simulate transmission chains
#' using these parameters
#' and create and assess plausible scenarios
