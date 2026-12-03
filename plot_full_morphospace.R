setwd("Thesis")

library(ggplot2)
library(ggrepel)

source("Uni/compile_dataframes_clusters.R")

plot_pcoa <- function(pcoa_results, filename, Color, Shape, color_legend, shape_legend, 
                        axes = c(1, 2), Label=NULL, filter_out=c(), palette=NULL) {
    Color <- Color[!rownames(pcoa_results$vectors.cor) %in% filter_out]
    Shape <- Shape[!rownames(pcoa_results$vectors.cor) %in% filter_out]
    Label <- Label[!rownames(pcoa_results$vectors.cor) %in% filter_out]
    pcoa_results$vectors.cor <- pcoa_results$vectors.cor[!rownames(pcoa_results$vectors.cor) %in% filter_out,]
    p <- ggplot(data = pcoa_results$vectors.cor, aes(x = .data[[paste0("Axis.", axes[1])]], y = .data[[paste0("Axis.", axes[2])]], color=Color, shape=Shape)) +
        geom_point(size = 9, alpha = 1) +
        labs(x = paste0("Axis ",axes[1]," (", round(pcoa_results$values$Rel_corr_eig[axes[1]] * 100, 2), "%)"),
            y = paste0("Axis ",axes[2]," (", round(pcoa_results$values$Rel_corr_eig[axes[2]] * 100, 2), "%)"),
            color = color_legend, shape = shape_legend) +
        theme(axis.text = element_text(size=40),
              axis.title = element_text(size=40,face="bold"),
              legend.title = element_text(size=35), 
              legend.text = element_text(size=15),
              legend.position = "bottom"
              ) +
        guides(
            colour = guide_legend(nrow = 1)
        )
    if (!is.null(Label)){
        p <- p + geom_text(aes(label = Label), size = 5, alpha = 1, nudge_x = 0.01, nudge_y = 0.01)
    }
    if (!is.null(palette)){
        p <- p + 
            scale_color_continuous(palette = palette) +
            guides(
                color = guide_colorbar(order = 1),
                shape = guide_legend(order = 2)
            )
    }
    print(p)
    ggsave(filename, plot = p, width = 14, height = 14, units = "in")
}


# Full with specimen number
plot_pcoa(pcoa_results, "X.svg",
          Color = filtered_compiled$Type, Shape = filtered_compiled$Type,
          color_legend = "Type", shape_legend = "Type",
          axes = c(1,2), Label = filtered_compiled$Specimen)
# Removed outlier and label by morphotype
plot_pcoa(pcoa_results, 
          Color = filtered_compiled$Type, Shape = filtered_compiled$Type,
          color_legend = "Type", shape_legend = "Type",
          axes = c(1,2), filter_out=c("Wacey18_03c"), Label = filtered_compiled$Morphotype)
# No labels
plot_pcoa(pcoa_results, filename = "Total_morphospace_type.svg",
          Color = filtered_compiled$Type, Shape = filtered_compiled$Type,
          color_legend = "Type", shape_legend = "Type",
          axes = c(1,2))
plot_pcoa(pcoa_results, filename = "Total_morphospace_type_13.svg",
          Color = filtered_compiled$Type, Shape = filtered_compiled$Type,
          color_legend = "Type", shape_legend = "Type",
          axes = c(1,3))
# No labels, focus on morphologies
plot_pcoa(pcoa_results, filename = "Total_morphospace_morphology_13.svg",
          Color = filtered_compiled$Morphology, Shape = filtered_compiled$Type,
          color_legend = "Type", shape_legend = "Morphology",
          axes = c(1,2), Label = NULL, filter_out=c())


plot_pcoa(pcoa_results, filename = "Total_max_sheath.svg",
          Color = filtered_compiled$Max_Colonial_sheath_Thickness, Shape = filtered_compiled$Type,
          color_legend = "Max Sheath \nThickness",
          shape_legend = "Type",
          axes = c(1,2))
plot_pcoa(pcoa_results, 
          Color = filtered_compiled$N_cells, Shape = filtered_compiled$Type,
          color_legend = "Number of cells", shape_legend = "Type",
          axes = c(1,2), Label = filtered_compiled$Morphotype)

plot_pcoa(pcoa_results, filename = "Total_total_area.svg",
          Color = filtered_compiled$Total_Area, Shape = filtered_compiled$Type,
          color_legend = "Total area", shape_legend = "Type",
          axes = c(1,2), Label = NULL,
          palette = c("#DE2D26", "#FC9272", "#FEE0D2"))

plot_pcoa(pcoa_results, 
          Color = filtered_compiled$Total_Area, Shape = filtered_compiled$Type,
          color_legend = "Total area", shape_legend = "Type",
          axes = c(1,2))#, filter_out=c("Buick90_05h1"))



#Rather than omitting pseudofossils, consider creating a version of the figure with them being grayed out
plot_pcoa(pcoa_results, 
          Color = filtered_compiled$Morphology, Shape = filtered_compiled$Type,
          color_legend = "Type", shape_legend = "Morphology",
          axes = c(1,2), Label = filtered_compiled$Morphotype, filter_out=rownames(pseudo_df))







## Plot without filtering
dissimilarity <- daisy(compiled_df[,!colnames(compiled_df) %in% filter_out], "gower", type = list(symm = c("Colonial_matrix_Presence", "Measurable_colonial_wall")))
pcoa_results <- pcoa(dissimilarity, "lingoes")

plot_pcoa(pcoa_results, filename = "NoFiltering_morphospace_type.svg",
          Color = filtered_compiled$Type, Shape = filtered_compiled$Type,
          color_legend = "Type", shape_legend = "Type",
          axes = c(1,2))

