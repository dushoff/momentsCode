library(shellpipes)
library(dplyr)
library(purrr)
library(tidyr)
loadEnvironments()


## how long to run
tMax <- 500
# epidemic parameters
setGamma <- 1
tProb <- 1 ## could fiddle with transmission probabilities, but that might be equivalent to another time rescaling
popSize <- 1e4 ## popSize is a parameter, and belongs here
seed <- seed0


IBM_sim <- map(B0, function(x) {
  out <-IBM_hist(setBeta = x, seed = seed, popSize = popSize, tProb = tProb
         ,tMax = tMax,
         setGamma = setGamma)
  })

IBM_results <- map(IBM_sim, "df") |> bind_rows()

dir.create("IBM_results", showWarnings = FALSE)
saveRDS(IBM_results, paste0("IBM_results/IBM_seed", seed, ".rds")
)
s_info <- sessionInfo()
saveEnvironment()
