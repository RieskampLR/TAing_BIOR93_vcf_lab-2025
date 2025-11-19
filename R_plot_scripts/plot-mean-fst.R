#!/bin/Rscript

library(tidyverse)
library(ggpubr)

"
This R script is designed to visualize population genetic differentiation 
using FST values derived from VCFtools. 

It takes FST data as input and:
- organizes it into 100Kbp windows along specified chromosomes.
- calculates the mean FST for each window.
- filters out any windows with fewer than 10 data points

This visualization aids in understanding evolutionary patterns and potential 
areas of interest for further genetic study.

INPUT: file_name.weir.fst
OUTPUT:file_name-fst-plot.png

André Bourbonnais
andbou95@gmail.com
2024-05-05
"



# Set a theme
fig <- theme(
  panel.grid.major = element_blank(),  # Remove major gridlines
  panel.grid.minor = element_blank(),  # Remove minor gridlines
  axis.ticks = element_line(size = 1, color = "black"),  # Bold ticks
  axis.text.x = element_text(face = "bold", color = "black"),  # Bold x-axis text
  axis.text.y = element_text(face = "bold", color = "black"),  # Bold y-axis text
  axis.title.x = element_text(face = "bold", size = 12),  # Bold x-axis title
  axis.title.y = element_text(face = "bold", size = 12),  # Bold y-axis title
  panel.background = element_blank(),  # Remove panel background
  panel.border = element_rect(colour = "black", fill=NA), # Add border around plot
  legend.position = "bottom",
  legend.title = element_blank(),  # Remove the legend title
  legend.background = element_blank(),  # Remove legend background box
  legend.key = element_blank(),  # Remove the background for the legend symbols
  legend.text = element_text(face = "bold")  # Bold legend text  
)

# To get file input from user
args = commandArgs(trailingOnly=TRUE)

# Error message
if (length(args)< 1) {
  stop("Requires output from vcftools --FST option:
       Rscript fst-plot.R <file_name>.weir.fst",
       call.=FALSE)
}

# Load in data
fst <- read_delim(args[1], delim = "\t")

# Change the column names
colnames(fst) <- c("CHROM", "POS", "FST")

# Get the name of the file
file_name <- basename(args[1])
sample_name <- gsub(".weir.fst", "", file_name)

# Base pair window size to calculate average FST.
window_size <- 100000 

# Subset the data for chromosomes 5 and Z
fst_filtered <- fst %>%
  na.omit() %>%
  mutate(
    window = (floor(POS/window_size) * window_size) + (window_size / 2)
  ) %>%
  group_by(CHROM, window) %>%
  summarize(
    mean_window_fst = mean(FST),  # Calculate mean FST per window
    count = n(), .groups = "drop") %>%
  filter(count > 10)  # Filter out windows with few sites

# Generate two plots per chromosome
fst_plot <- fst_filtered %>% 
  ggplot(aes(x = window, y = mean_window_fst)) +
  geom_line() +
  facet_wrap(~ CHROM, scales = "free_x", ncol = 1) +
  labs(
    x = "Chromosome Position in 100Kbp Window", 
    y = "Mean Fst",
    title = sample_name) +
  fig

# Save fst_plot as .png
ggsave(paste(sample_name, "fst-plot.png", sep = "_"),
       plot = fst_plot, 
       width = 10, 
       height = 10, 
       units = "in", 
       dpi = 300)