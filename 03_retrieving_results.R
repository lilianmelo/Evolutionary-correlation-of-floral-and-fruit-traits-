# rm(list=ls())
library(corHMM)
library(OUwie)
library(parallel)

# setwd("~/2022_flower-size-houwie")
# setwd("~/Desktop/flower_fruit_correlations/melastomataceae_pilot")
# setwd("~/Desktop/flower_fruit_correlations/corrections_2025")

all_model_results <- list.files()
all_model_results <- subset(all_model_results, grepl("_8states_run2", all_model_results))
model_names <- gsub("_8states_run2.Rsave","",all_model_results)

all_results <- list()
for(i in 1:length(all_model_results)) {
  load(paste0("",all_model_results[i]))
  if(exists("res")) {
    all_results[[i]] <- res
    names(all_results)[i] <- model_names[i]
  }
  remove(res)
}

model_table <- getModelTable(all_results, type="AICc")
model_table <- round(model_table, 3)
write.csv(model_table, file="model_table_results.csv")

average_pars <- getModelAvgParams(all_results, type="AICc")
write.csv(average_pars, file="average_pars.csv")

mean(exp(average_pars$expected_mean[average_pars$tip_state=="dry_colored"]))
mean(exp(average_pars$expected_mean[average_pars$tip_state=="dry_white"]))
mean(exp(average_pars$expected_mean[average_pars$tip_state=="fleshy_colored"]))
mean(exp(average_pars$expected_mean[average_pars$tip_state=="fleshy_white"]))

citation ("geodata")

# what the tip values are expected to be when accounting for the models of evolution
# that is a way to integrate the other parameter of the model
boxplot(exp(average_pars$expected_mean)~average_pars$tip_state, xlab="tip state", ylab="expected mean (petal length)")

library(ggplot2)
library(dplyr)
# Define pastel colors for the violins
pastel_colors <- c("orchid4", "salmon", "#b22222", "lightgoldenrod2")
group_counts <- average_pars %>%
  group_by(tip_state) %>%
  summarise(n = n()) %>%
  mutate(label = paste0("n = ", n)) # Create labels like "n = [number]"


# Create the violin plot
pdf("boxplot_houwie_melas_fruit_flower_cor.pdf", height=4, width=4)
ggplot(average_pars, aes(x = tip_state, y = exp(expected_mean), fill = tip_state)) +
  geom_boxplot(outlier.shape = NA, alpha = 0.8) + # Box plot without outliers
  geom_jitter(aes(color = tip_state), width = 0.2, alpha = 0.6, size = 1.5) + # Jittered data points
  geom_text(data = group_counts, aes(x = tip_state, y = max(average_pars$expected_mean) + 0.5, label = label), 
            inherit.aes = FALSE, size = 4) + # Add group counts above the boxes
  scale_fill_manual(values = pastel_colors) + # Fill colors for boxes
  scale_color_manual(values = pastel_colors) + # Colors for jittered points
  scale_x_discrete(labels = c(
    "dry_colored" = "dry & colored",
    "dry_white" = "dry & white",
    "fleshy_colored" = "fleshy & colored",
    "fleshy_white" = "fleshy & white"
  )) +
  theme_minimal() +
  labs(
    title = "",
    x = "",
    y = "Expected Petal Length (mm)"
  ) +
  theme(
    legend.position = "none",
    text = element_text(size = 10)
  )
dev.off()



