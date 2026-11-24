library(dplyr)
library(purrr)
library(tidyr)
library(deSolve)
library(shellpipes)
loadEnvironments()


TimeSim <- map_dfr(B0, function(beta){
   return(data.frame(sim(B0=beta,
                         finTime=finTime,
                         timeStep=finTime/steps,
                         y0=y0
                         ),
                     B0 = beta
                    )
        )
 }
 )

saveEnvironment()


