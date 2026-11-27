library(shellpipes)
library(dplyr)
library(purrr)
library(ggplot2)
library(tidyr)
library(deSolve)
loadEnvironments()


## how long to run
tMax <- 2e3
# epidemic parameters
setGamma <- 1
tProb <- 1 ## could fiddle with transmission probabilities, but that might be equivalent to another time rescaling
popSize <- 1e4 ## popSize is a parameter, and belongs here
seed <- 240
##when record the Rcs

#run the IBM_for_v1.R for each values in setBeta
IBM_sim <- map(B0, function(x) {
 tpeak <- peakAssigner(B0=x,
               timeStep=1e-3, 
               y0 = 1/popSize) 
 rel2peak <- c(1, 1.5, 2) 
  out <-IBM_hist(setBeta = x, seed = seed, popSize = popSize, tProb = tProb
         ,tMax = tMax,
         rel2peak = rel2peak,
         tpeak = tpeak,
         setGamma = setGamma)
  })

IBM_results <- map(IBM_sim, "df") |> bind_rows()
IBM_pop <- map(IBM_sim, "popdf") |> bind_rows()
#repeat each row n times where n is the corresponding value in count column
IBM_v1_results_rep <- IBM_results |> uncount(weights = count,
                                                .remove = TRUE) 

s_info <- sessionInfo()
saveEnvironment()
