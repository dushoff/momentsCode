library(shellpipes)
library(dplyr)
library(tidyr)
loadEnvironments()
library(ggplot2); theme_set(theme_bw()
                           + theme(
                             axis.title.x = element_text(size = 10)
                             ,strip.text = element_text(size = 10)
                             , axis.title.y = element_text(size = 10)
                             , axis.text = element_text(size = 6)
                             , legend.title = element_text(size = 8),
                             legend.key.size = unit(0.1, "cm"),
                             legend.text     = element_text(size = 13),
                             legend.margin   = margin(0, 0, 0, 0),
                             panel.grid = element_blank()
                           )
)
library(patchwork)
startGraphics(height=7, width = 7) 

finalP <- (plotS / StatPlot) +
  plot_layout(height= c(1,3)) +
  plot_annotation(tag_levels ="a", tag_suffix  = ")")

print(finalP)
