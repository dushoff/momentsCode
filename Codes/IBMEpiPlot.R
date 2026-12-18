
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
                              legend.text     = element_text(size = 8),
                              legend.margin   = margin(0, 0, 0, 0),
                              panel.grid = element_blank()
                            )
)

startGraphics(height=3, width = 7) 



options(warn = 1)
dSIR <- dSIR |> select(S,I,R,time, beta, rel2peak) |> mutate(seed = "det")
IBM_Epipooled <- IBM_Epipooled |> filter(real_outbreak) |> mutate(seed = as.character(seed),
                        rel2peak = as.numeric(rel2peak))

smr <- IBM_Epipooled |> group_by(beta) |> summarise(n = length(unique(seed)),
                                                            .groups = "drop")

df <- bind_rows(dSIR, IBM_Epipooled)


plotS <-( df |> arrange(seed == "det") |> ggplot() 
       +   geom_line(aes(x = rel2peak, y = S, group = seed, color = seed == "det"))
#        +  geom_line(aes(x = rel2peak, y = I, group = seed, color = seed == "det"), linetype = "dashed")
       +  scale_color_manual(
           values = c("FALSE" = "grey90", "TRUE" = "black")
         )
       +   geom_text(data = smr,
                               aes(x = Inf,
                                   y = Inf,
                                   label = sprintf("paste(n ==%d)",
                                                   n)
                               ),
                               parse = TRUE,
                               inherit.aes = FALSE,
                               size = 2,
                               hjust = 1.1,
                               vjust = 1.8)
       + facet_wrap(~beta, labeller = as_labeller(function(x){
         paste0("R[0] ==",x) }, default = label_parsed
       ) 
       )
       + xlab(bquote("t/"~t[peak]))
       + guides(color = "none")
       + ylab("Number of\n susceptibles")
       )
saveEnvironment()
print(plotS)
