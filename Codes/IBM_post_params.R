library(shellpipes)
library(dplyr)
library(purrr)
loadEnvironments()
# at minimum, what proportion of the population must get infected
thr_real_outbreak <- 0.05
rel2peak <- c(0.5, 1, 1.5, 2, 2.5)
Epirel2peak <- c(0.25, 0.5, 0.75, 1, 1.25, 1.5, 1.75, 2, 2.25, 2.5)

## per each run and for selected time, count the number of Ss, Is, and Is
epiSnap <- function(poll, t){
  nInf <- poll |> filter(iTime <= t, rTime > t) |>  nrow()
  nRec <- poll |> filter(rTime <= t) |>  nrow()
  nSus <- nrow(poll) - (nInf + nRec)
  df <- data.frame(
                   I = nInf,
                   S = nSus,
                   R = nRec,
                   calenderT = t)
}


## per each run and for selected time, leave the susceptible out and label
# the remaining individuals based on their health state
snapshot <- function(poll, t){
  sec <- poll |> filter(!is.na(infector), iTime <= t) |>
    count(infector, name = "num_cases"
          )
  poll |> filter(!is.na(iTime), iTime <= t) |>
    left_join(sec, by = c(index = "infector") ) |>
    mutate(num_cases = coalesce(num_cases, 0L),
           status = if_else(rTime <= t, "3", "2"))
}




# realization of IBMpeak
IBMPeak <- function(p, dt = 0.1){
  it <- na.omit(p$iTime)
  h <- hist(it, breaks = seq(0, max(it) + dt, by = dt), plot = FALSE)
  h$mids[which.max(h$counts)]
}

# count file
countSeedFile <- function(f, deterministic = TRUE){
  readRDS(f) |> group_by(beta, seed) |>
    group_modify(function(outbreak, b){
      finalsize <- sum(!is.na(outbreak$iTime)) 
      real_outbreak = finalsize > thr_real_outbreak*nrow(outbreak)
      if(!real_outbreak) return(tibble(finalsize = finalsize,
                                       real_outbreak = FALSE))
      if(deterministic){
        tp <- DetTpeak$tpeak[DetTpeak$beta == b$beta]
      }else{
        tp <- IBMPeak(outbreak)
      }
      times <- c(setNames(rel2peak*tp, paste0(rel2peak, "tpeak")), over = Inf)
      imap(times, function(t,lab){ snapshot(outbreak, t) |>
          count(status, num_cases) |> mutate(time = lab)}) |> bind_rows() |>
        mutate(finalsize = finalsize, real_outbreak = TRUE)
    }) |> ungroup()
  
}

# EpiSeries file
EpiSeries <- function(f, deterministic = TRUE){
  readRDS(f) |> group_by(beta, seed) |>
    group_modify(function(outbreak, b){
      finalsize <- sum(!is.na(outbreak$iTime)) 
      real_outbreak = finalsize > thr_real_outbreak*nrow(outbreak)
      if(!real_outbreak) return(tibble(finalsize = finalsize,
                                       real_outbreak = FALSE))
      if(deterministic){
        tp <- DetTpeak$tpeak[DetTpeak$beta == b$beta]
      }else{
        tp <- IBMPeak(outbreak)
      }
      times <- c(setNames(Epirel2peak*tp, paste0(Epirel2peak)))
      imap(times, function(t,lab){ epiSnap(outbreak, t) |>
           mutate(rel2peak = lab)}) |> bind_rows() |>
        mutate(finalsize = finalsize, real_outbreak = TRUE)
    }) |> ungroup()
  
}

files <- list.files("IBM_results", "^IBM_seed\\d+\\.rds",
                    full.names = TRUE)




saveEnvironment()