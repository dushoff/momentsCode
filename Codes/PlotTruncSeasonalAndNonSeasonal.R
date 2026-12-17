library(shellpipes)
loadEnvironments()

library(dplyr)
library(patchwork)
library(tidyr)
library(deSolve)
library(purrr)
startGraphics(width=6, height=4)

library(ggplot2); sourceFiles()
#cohortXlabel <- bquote("[0,"~t[f]~"]"~"infections"~"/"~"total"~"infections"~"("~"t<"~t[f]~")")
cohortXlabel <- bquote("Initial infectious cohort size"/~"(0,"~t[f]~"]"~"infections")

res_mat_total <- bind_rows(res_mat_seasonal |> filter(finTime %in% c(10, 100, 300)), res_mat)
res_mutated <- (res_mat_total
		|> mutate( B0 = as.factor(B0)
			, alpha = as.factor(alpha)
			, stdv = sqrt(totalVRc_simplified)
		        , Kr = totalVRc_simplified/muRc^2
                        , inv_portion = (1/portion - 1)
                        )
)

kappaPlot<-(ggplot(res_mutated)
           + geom_point(aes(inv_portion, Kr, color = B0, shape = alpha
            ))
	   + geom_line(aes(inv_portion, Kr, color = B0, linetype = alpha
            ))  
          + scale_x_continuous(
             trans = "log",
             breaks = function(x) {
             sort(unique(scales::breaks_log()(x)))
                           },
             labels = function(x) sprintf("%.2g", x)
             )
         + scale_linetype_discrete(
				name = "Model",
				labels = c("SIR", "SIRS")
				) +
	scale_shape_discrete(
				name = "Model",
				labels = c("SIR", "SIRS")
				)
         + geom_hline(yintercept = 1, linetype = "dashed", alpha = 0.7)
         #  + theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust = 1))
		+ labs( color = bquote(R[0])
				, x = cohortXlabel
        , y = bquote("Dispersion ("*kappa*")"))
	  + theme(legend.key.width = unit(1.5, "cm"))
						
)#
print(kappaPlot)
