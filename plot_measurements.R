setwd("Thesis")

library(ggplot2)
library(ggrepel)

source("Uni/compile_dataframes_clusters.R")

## Study each factor separately
histogram_factor <- function(df, filename, grouping, factor, x_label, min_x, max_x, by) {
    svg(filename, width=14, height=4, pointsize = 15)
    p <- ggplot(data = df, aes(x = .data[[factor]], fill=.data[[grouping]])) +
        geom_histogram(breaks = seq(min_x, max_x, by)) +
        #geom_bar() +
        labs(x = x_label,
            y = "Number of specimens") +
        scale_x_continuous(breaks = seq(min_x, max_x, by)) +
        theme(axis.text = element_text(size=20),
              axis.title = element_text(size=20,face="bold"),
              legend.title = element_text(size=25), 
              legend.text = element_text(size=20)
              )
    print(p)
    dev.off()
}
get_stats <- function(df, grouping, factor){
    groups <- unique(df[,grouping])
    for(g in groups){
        sub_df <- df[df$Type == g,c(grouping, factor)]
        print(sort_by(sub_df, sub_df[,factor]))
        print(sum(is.na(sub_df)))
        print(mean(10^sub_df$Max_Cell_Area[-c(nrow(sub_df)-1,nrow(sub_df))], na.rm=TRUE))
    }
}

# Main plots
## Max Cell Area
histogram_factor(compiled_df, "Max_Cell_Area.svg", "Type", "Max_Cell_Area", expression(bold("log"[10]*"-transformed Maximum Cell Area (µm²)")), min_x = -1, max_x = 6, by=0.5)
get_stats(compiled_df, "Type", "Max_Cell_Area")
## Min Extended Envelope
histogram_factor(compiled_df, "Min_ExtraEnvelope.svg", "Type", "Min_ExtraEnvelope_Thickness", expression(bold("log"[10]*"-transformed Minimum Extended Envelope Thickness (µm)")), min_x = -2, max_x = 1.5, by = 0.20)
get_stats(compiled_df, "Type", "Min_ExtraEnvelope_Thickness")
## Max Circularity
histogram_factor(compiled_df, "Max_Circularity.svg", "Type", "Max_Cell_Circularity", "Maximum Cell Circularity", 0, 1, 0.1)

## Max Total area
histogram_factor(compiled_df, "Max_Total_Area.svg", "Type", "Total_Area", expression(bold("log"[10]*"-transformed Total Area (µm²)")), min_x = -1, max_x = 6, by=0.5)
## Boundary differences
histogram_factor(compiled_df, "Boundary_differences.svg", "Type", "Boundary_Dimension_Difference", "Difference in Boundary Dimensions", 0, 4, 1)


histogram_factor(compiled_df, "Morphology", "Max_Cell_Area", "log10-transformed Maximum Cell Area (µm²)", min_x = -1, max_x = 7, by=0.5)
histogram_factor(compiled_df, "Type", "Total_Area", "log10-transformed Total Area (µm²)", min_x = -1, max_x = 7, by=0.5)
histogram_factor(compiled_df, "Morphology", "Total_Area", "log10-transformed Total Area (µm²)")
histogram_factor(compiled_df, "Morphology", "Min_ExtraEnvelope_Thickness", "log10-transformed Minimum Extra Envelope Thickness")
histogram_factor(compiled_df, "Type", "Max_Colonial_sheath_Thickness", "log10(Maximum Colonial Sheath Thickness (µm))", min_x = -2, max_x = 2, by = 0.20)
histogram_factor(compiled_df, "Morphology", "Max_Colonial_sheath_Thickness", "log10-transformed Maximum Colonial Sheath Thickness")

histogram_factor(compiled_df, "Type", "Min_Colonial_sheath_WALL_Thickness", "log10-transformed Minimum Colonial Sheath Thickness (µm)", min_x = -2, max_x = 0.8, by = 0.20)
histogram_factor(compiled_df, "Morphology", "Min_Colonial_sheath_WALL_Thickness", "log10-transformed Minimum Colonial Sheath Thickness") #Add filament case

histogram_factor(compiled_df, "Max_Circularity.svg", "Type", "Max_Cell_Circularity", "Maximum Cell Circularity", 0, 1, 0.1)
get_stats(compiled_df, "Type", "Max_Cell_Circularity")
histogram_factor(compiled_df, "Morphology", "Max_Cell_Circularity", "Maximum Cell Circularity")

histogram_factor(compiled_df, "Type", "Min_Cell_Aspect_Ratio", "log10-transformed Minimum Cell Aspect Ratio", 0, 1, 0.05)
histogram_factor(compiled_df, "Morphology", "Min_Cell_Aspect_Ratio", "log10-transformed Minimum Aspect Ratio")

histogram_factor(compiled_df, "Type", "N_cells", "Population size", -0.2, 2, 0.2)
histogram_factor(compiled_df, "Morphology", "N_cells", "log10-transformed Population size")


get_stats(compiled_df, "Type", "Boundary_Dimension_Difference")
compiled_df[,c("Specimen", "Boundary_Dimension_Difference")]

#Rather than omitting pseudofossils, consider creating a version of the figure with them being grayed out
ggplot(data = compiled_df[compiled_df$Type != "Pseudofossil",], aes(x = Max_Cell_Circularity, y = Min_Cell_Aspect_Ratio, color=Morphology, shape=Type)) +
        geom_point(size = 9, alpha = 1) +
        labs(x = paste("Max_Cell_Circularity"),
            y = paste("Min_Cell_Aspect_Ratio"),
            color = "Morphology", shape = "Type") +
        theme(axis.text = element_text(size=20),
              axis.title = element_text(size=20,face="bold"),
              legend.title = element_text(size=20), 
              legend.text = element_text(size=15)
              )
ggplot(data = compiled_df[compiled_df$Type != "Pseudofossil",], aes(x = Max_Cell_Circularity, y = Min_Cell_Aspect_Ratio, color=Morphology, shape=Type)) +
        geom_point(size = 9, alpha = 1) +
        labs(x = paste("Max_Cell_Circularity"),
            y = paste("Min_Cell_Aspect_Ratio"),
            color = "Morphology", shape = "Type") +
        theme(axis.text = element_text(size=20),
              axis.title = element_text(size=20,face="bold"),
              legend.title = element_text(size=20), 
              legend.text = element_text(size=15)
              )
ggplot(data = compiled_df, aes(x = Max_Cell_Circularity, y = Min_Cell_Aspect_Ratio, color=Morphology, shape=Type)) +
        geom_point(size = 9, alpha = 1) +
        labs(x = paste("Max_Cell_Circularity"),
            y = paste("Min_Cell_Aspect_Ratio"),
            color = "Morphology", shape = "Type") +
        theme(axis.text = element_text(size=20),
              axis.title = element_text(size=20,face="bold"),
              legend.title = element_text(size=20), 
              legend.text = element_text(size=15)
              )

## Record the variance contained in the axes
{svg("ScreePlot_Total.svg", width=14, height=5, pointsize = 10)
barplot(pcoa_results$values$Rel_corr_eig, names.arg = 1:length(pcoa_results$values$Rel_corr_eig), ylim=c(0, 0.06), xlab="Axis number", ylab="Fraction of the variance explained")
dev.off()}

## Record the variance contained in the axes
{svg("ScreePlot_Fossil.svg", width=14, height=5, pointsize = 10)
barplot(fossil_pcoa_results$values$Rel_corr_eig, names.arg = 1:length(fossil_pcoa_results$values$Rel_corr_eig), ylim=c(0, 0.11), xlab="Axis number", ylab="Fraction of the variance explained")
dev.off()}






