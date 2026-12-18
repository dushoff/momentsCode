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

# deterministic SIR simulation
dSIR <- map_dfr(B0, function(beta){
  tpeak <- DetTpeak[DetTpeak$beta == beta, "tpeak"][[1]]
(sim(B0=beta,
       finTime= (max(Epirel2peak))*tpeak,
      timeStep= 1e-3,
       y0 = 1/popSize)
      ) |> mutate(beta = beta,
                  rel2peak = time/tpeak,
                  S = x*popSize,
                  I = y*popSize,
                  R = r*popSize)
      })
# collect all IBM simulations with different seeds
IBM_Epipooled <- map(files, EpiSeries) |> bind_rows()


saveEnvironment()