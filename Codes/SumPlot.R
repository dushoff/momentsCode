
library(shellpipes)
library(dplyr)
library(tidyr)
library(ggh4x)
loadEnvironments()
library(ggplot2); theme_set(theme_bw()
                            + theme(
                              axis.title.x = element_text(size = 10)
                              ,strip.text = element_text(size = 10)
                              , axis.title.y = element_text(size = 10)
                              , axis.text = element_text(size = 6)
                              , legend.title = element_text(size = 8),
                              legend.key.size = unit(0.35, "cm"),
                              legend.text     = element_text(size = 14),
                              legend.margin   = margin(0, 0, 0, 0),
                              panel.grid = element_blank()
                              )
)

startGraphics(height=4.5, width = 7) 
peakLevels <- c("0.5tpeak", "1tpeak",  "2tpeak")


time_labs <- c(`0.5tpeak` = "0.5~t[peak]",
               `1tpeak` = "t[peak]",
               `1.5tpeak` = "1.5~t[peak]",
               `2tpeak` = "2~t[peak]",
               `2.5tpeak` = "2.5~t[peak]")

status_labs <- c("Infected",
                 "Recovered",
                 "Either")
status_levels <- c("2", "3", "2.5")

options(warn = 1)

# keeping real_outbreaks
captured <- IBM_pooled |> filter(real_outbreak) |> 
  select(seed, beta, time, status, num_cases,n) |>
  filter(!(time %in% c("over", "1.5tpeak", "2.5tpeak")),
         status != 2.5
         )

# calculating kappa and mean for every simulation
HistSum <- captured |> group_by(beta, seed, time, status) |>
  summarise(mu = weighted.mean(num_cases, n),
            v = weighted.mean((num_cases - mu)^2,n),
            .groups = "drop"
  ) |> mutate(kappa = (v  - mu)/mu^2,
              time = factor(time,
                           levels = peakLevels,
                           labels = peakLevels
  ),
  beta = factor(beta),
  betalab = paste0("R0 ==", as.character(beta)),
  status = factor(status, 
                  levels = status_levels,
                  labels = status_labs)
  ) |> filter(!is.na(kappa)
            )

smr <- HistSum |> group_by(beta, time, status) |> summarise(n = n(),
                                                           .groups = "drop")
wd <- 0.5

LHistSum <- HistSum |> pivot_longer(cols = c(mu, kappa), names_to = "stats",
                        values_to = "val")
 
StatPlot <- ( LHistSum   |>
             ggplot() 
          + aes(val, after_stat(density*width),
                group = factor(stats, levels = c("mu", "kappa")),
                fill = factor(stats, levels = c("mu", "kappa"))
                )
           + geom_histogram(
                            binwidth= wd,
                            position = position_dodge(preserve = "single"))
           + xlab(bquote("Statistics: mean ("*mu*") and dispersion ("*kappa*") of secondary cases"))
           + ylab("Proportion across runs")
           + guides(color = "none")
          + geom_text(data = smr,
                      aes(x = Inf,
                          y = Inf,
                          label = sprintf("paste(n ==%d)",
                                         n)
                                               ),
                      parse = TRUE,
                      inherit.aes = FALSE,
                      size = 2.2,
                      hjust = 1.1,
                      vjust = 1.8)
          + xlim(NA, 5)
          + scale_y_continuous(breaks = c(0, 0.5, 1))
        #  + guides(fill = "none")
           + facet_nested( time~status + beta,
                          nest_line = element_line(color = "grey"),
                          solo_line = TRUE
                        ,labeller = labeller(time = as_labeller(time_labs,
                                                                default = label_parsed),
                                             beta = as_labeller(function(x) paste0("R[0] ==",x),
                                             default = label_parsed)
           ))          + scale_fill_discrete( name = NULL
                                              , labels = scales::label_parse())
           + theme( panel.spacing.x = unit(c(0.1, 0.1, 0.4,
                                             0.1, 0.1), "lines"),
                   strip.background = element_blank())
)

saveEnvironment()

print(StatPlot)

