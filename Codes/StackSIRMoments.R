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
cohortFig <- ((incidence   + susceptible)/raw_moments_plot)

print(cohortFig
                + plot_annotation(tag_levels ="a", tag_suffix  = ")")
#                + plot_layout(guides = "collect")
)
