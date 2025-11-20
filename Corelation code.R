#Load libraries
library(tidyverse)
library(dplyr)
library(ggpubr)  # optional, for correlation coefficient plotting

#Read your Excel file
library(readxl)
data <- read_excel("CorrelationData2.xlsx", sheet= 1)

#Convert categorical variables to factors
data <- data %>%
  mutate(
    Treatment = factor(Treatment),
    Zone = factor(Zone),
    Concentration = factor(Concentration)  # categorical for shape/color mapping
  )


#scatterplot
ggplot(data, aes(x = Distance, y = Latency, color = Concentration)) +
  geom_point(size = 2, alpha = 0.7) +
  
#Spearman's correlation coefficient
stat_cor(method = "spearman", label.x = 1, label.y = 350) +
  
  geom_smooth(method = "lm", se = FALSE, linewidth = 1) +
  facet_grid(Treatment ~ Zone) +
  scale_x_continuous(
    limits = c(0, 8),
    breaks = seq(0, 8, by = 1),
    name = "Distance travelled before investigating (m)"
  ) +
  scale_y_continuous(
    limits = c(0, 400),
    breaks = seq(0, 400, by = 100),
    name = "Latency to investigate each zone (s)"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major = element_blank(),  # remove major grid lines
    panel.grid.minor = element_blank(),  # remove minor grid lines
    panel.border = element_blank(),      # optional: remove border
    axis.line = element_line(color = "black")  # adds clean black axis lines
  ) +
  labs(
    title = "Distance vs Latency across Treatments, Concentrations, and Zones",
    color = "Concentration"
  )

#Perform Spearman correlation per Treatment × Concentration × Zone
spearman_results <- data %>%
  group_by(Treatment, Zone, Concentration) %>%
  summarise(
    spearman_rho = cor(Distance, Latency, method = "spearman"),
    p_value = cor.test(Distance, Latency, method = "spearman")$p.value,
    .groups = "drop"
  )

#Print the results
print(spearman_results)
