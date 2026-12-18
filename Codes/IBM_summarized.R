library(shellpipes)
library(dplyr)
library(purrr)
library(deSolve)
loadEnvironments()



# popSize
popSize <- nrow(readRDS(files[1]))/length(B0)

# deterministic tpeak
DetTpeak <- tibble(beta = B0,
                   tpeak = map_dbl(B0,
                                   function(x) {peakAssigner(B0 = x,
                                                             timeStep = 1e-3,
                                                             y0 = 1/popSize)
                                   }
                   ))
# collect all IBM simulations with different seeds
IBM_pooled <- map(files, countSeedFile) |> bind_rows()


saveEnvironment()