library(dplyr)
library(patchwork)
library(tidyr)
library(deSolve)
library(purrr)
library(shellpipes)
loadEnvironments()
startGraphics(width=7, height=5)
library(ggplot2); sourceFiles()
txlabel <- "Time"
cutoff  <- 4
Thr <- 1.2
TimeSim <- TimeSim |> group_by(B0) |> mutate(tpeak = time[which.max(inc)],
                                   Rcp = Rc[which.min(abs(time - Thr*tpeak))],
                                   tCut = time[which.min(abs(time - Thr*tpeak))] ) |> ungroup()

TimeSim <- TimeSim |> filter(time <= tCut) |>
            mutate(survived = exp(-(tCut - time))
                , survivedSize = survived*cohortSize
                , survivedSize = survivedSize / sum(survivedSize)
                , cohortRc = Rcp - Rc)

print(unique(TimeSim$tCut))
print(unique(TimeSim$Rcp))

Rcplot  <- (TimeSim |>
                        ggplot(aes(cohortRc, survivedSize, color = as.factor(B0)))
                         + geom_line()
                         + labs(x = "Rc"
                        , y = "Emprical Rc Distribution"
                        , color = bquote(R[0])
                        )
                       #  + guides(color = "none")
#                         + scale_x_reverse()
                  #       + scale_y_log10()

)


incidence <- (TimeSim |>
                        ggplot(aes(mid_time, inc, color = as.factor(B0)))
                         + geom_line()
                         + labs(x = txlabel
                        , y = "Incidence"
                        , color = bquote(R[0])
                        )
                          + guides(color = "none")
                       # + scale_y_log10()


)
susceptible <- (TimeSim  |>
                        ggplot(aes(time, x, color = as.factor(B0)))
                        + geom_line()
                        + labs(x = txlabel
                       , y = "Susceptible"
                       , color = bquote(R[0])
                        )

)

############### Final Plot #############
cohortFig <- ((incidence / Rcplot))

print(cohortFig
                + plot_annotation(tag_levels ="a", tag_suffix  = ")")
#                + plot_layout(guides = "collect")
)
