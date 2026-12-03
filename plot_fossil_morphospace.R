setwd("Thesis")

library(ggplot2)
library(ggrepel)

source("Uni/compile_dataframes_clusters.R")

## Morphospace of only fossils
plot_pcoa(fossil_pcoa_results, "Fossil_morphologies.svg",
          Color = fossil_df$Morphology, Shape = NULL,
          color_legend = expression(bold("Morphology")), shape_legend = NULL,
          axes = c(1,2), filter_out=c())
plot_pcoa(fossil_pcoa_results, "Fossil_sheath.svg",
          Color = fossil_df$Max_Colonial_sheath_Thickness, Shape = NULL,
          color_legend = "Max Sheath Thickness", shape_legend = NULL,
          axes = c(1,2), Label=NULL)
plot_pcoa(fossil_pcoa_results, "Fossil_total_area.svg",
          Color = fossil_df$Total_Area, Shape = NULL,
          color_legend = "Total area", shape_legend = NULL,
          axes = c(1,2), Label=NULL)
plot_pcoa(fossil_pcoa_results, "Fosill_min_aspect_ratio.svg",
          Color = fossil_df$Min_Cell_Aspect_Ratio, Shape = NULL,
          color_legend = "Min Cell Aspect Ratio", shape_legend = NULL,
          axes = c(1,2), Label=NULL)

plot_pcoa(fossil_pcoa_results, 
          Color = fossil_df$Max_Colonial_sheath_WALL_Thickness, Shape = fossil_df$Type,
          color_legend = "Max Sheath Wall Thickness", shape_legend = "Type",
          axes = c(1,2), Label=fossil_df$Morphotype)
plot_pcoa(fossil_pcoa_results, 
          Color = fossil_df$N_cells, Shape = fossil_df$Type,
          color_legend = "Cell Number", shape_legend = "Type",
          axes = c(1,2), Label=fossil_df$Morphotype)

## Plot scree plot
