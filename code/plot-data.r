# Libraries
library(pacman)
p_load(tidyverse, ggplot2)

# Set theme for all plots
theme_set(theme_bw(base_size = 14, base_family = "arial") + 
            theme(panel.grid.major = element_blank(),
                  panel.grid.minor = element_blank(),
                  axis.text.x = element_text(angle = 45, hjust = 1),
                  legend.position = "bottom",
                  legend.title = element_blank(),
                  plot.title = element_text(hjust = 0.5, face = "bold")))

# Load data
# Interpretation details available in paper and "collect-data.r" script
d <- read_csv("data/total_data.csv")
