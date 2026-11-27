library(shellpipes)
library(dplyr)
loadEnvironments()
library(ggplot2); theme_set(theme_bw()
                            + theme(
                            axis.title.x = element_text(size = 10)
                            , axis.title.y = element_text(size = 10))
)

startGraphics(height=5) 
peakLevels <- c("1tpeak", "1.5tpeak", "2tpeak", "2.5tpeak")
label_wrap <- function(wrap_level) {
  sapply(wrap_level,function(x){
    paste("status =", x)
  })}

time_labs <- c(`1tpeak` = "t[peak]",
               `1.5tpeak` = "1.5~t[peak]",
               `2tpeak` = "2~t[peak]",
               `2.5tpeak` = "2.5~t[peak]")

status_labs <- c("Infectious",
                 "Recovered",
                 "Not susceptible")
status_levels <- c("2", "3", "2.5")

StatRes <- IBM_v1_results_rep |> 
  group_by(beta, time, status) |> 
  summarise(mean_cases = mean(num_cases, na.rm = TRUE),
            variance_cases = var(num_cases, na.rm = TRUE),
            .groups = "drop"
  ) |>
  mutate(time = factor(time, levels = peakLevels,
            labels = peakLevels
  ),
  beta = factor(beta),
  status = factor(status, 
                  levels = status_levels,
                  labels = status_labs),
  kpa = (variance_cases - mean_cases)/mean_cases^2
  )

EpiRes<- IBM_pop |> 
  filter(!(time == "over")) |>
  mutate(time = factor(time,
                       levels = peakLevels,
                       labels = peakLevels
  ),
  beta = factor(beta),
  status = factor(status,   levels = status_levels,
                  labels = status_labs
  ))
smrRes <- EpiRes |> left_join(StatRes, 
                              by = c("status","beta","time"),
                              keep = FALSE) |> mutate(beta = as.character(beta))
cPlot <- ( IBM_v1_results_rep |> filter(!(time == "over")) |>
             mutate(time = factor(time,
                                                      levels = peakLevels,
                                                      labels = peakLevels
                                  ),
                                        beta = factor(beta),
                                        status = factor(status, 
                                                        levels = status_levels,
                                                        labels = status_labs)) |>
          ggplot() +
	 aes(num_cases, after_stat(prop), fill=beta)
	+ geom_bar(position= position_dodge("preserve" = "single"), width= 0.8)
	+ xlab("Secondary cases")
	+ ylab("Proportion")
	+ geom_text(data = smrRes,
	               aes(x = Inf, y = Inf,
	                   label = sprintf("paste(R0==%s, ', ', n==%.0f, ', ',mu==%.2f,', ' ,kappa==%.2f)",
	                                               beta, tally, mean_cases, kpa),
	                   vjust = 1.8 + 1.5 * (as.integer(as.factor(beta)) - 1)
	               ),
	               parse = TRUE,
	               inherit.aes = FALSE,
	               size = 2,
	             hjust = 1.1)
	+ guides(color = "none")
	+ facet_grid(time~status,
	             labeller = labeller(status = function(x){
	  label_wrap(x)},
	  time = as_labeller(time_labs, default = label_parsed)
	             )
	)
	+ scale_color_viridis_d(option = "D" )
	
+ scale_fill_viridis_d(option = "D", name = "R0" )
+ theme(panel.grid = element_blank())
)
rcHistplot<- cPlot
print(cPlot)

