setwd("Thesis")

library(ggplot2)
library(ggrepel)

source("Uni/compile_dataframes_clusters.R")

#Examine variance explained, find a point where the values flatten
barplot(fossil_pcoa_results$values$Corr_eig, names.arg = 1:length(fossil_pcoa_results$values$Corr_eig))
knee <- 10
fossil_pcoa_results$values$Cum_corr_eig[knee]
#clustering <- diana(fossil_pcoa_results$vectors.cor[,1:knee])
#clustering <- agnes(fossil_dissimilarity, method="ward")
clustering <- agnes(fossil_pcoa_results$vectors.cor[,1:knee], method="ward")
clustering$order.lab <- fossil_df[clustering$order.lab, "Morphotype"]
clustering <- as.hclust(clustering)
dend <- as.dendrogram(clustering)
{svg("Dendrogram.svg", width=12, height=10, pointsize = 10)
par(mar = c(3, 0, 0, 12))
plot(dend, horiz=TRUE, xlim = c(attr(dend, "height"), -0.3), nodePar = list(lab.cex = 1.5, pch = NA))
dev.off()}
#Get best reasonable silhoutte score
sils <- c()
for(i in 2:(nrow(fossil_pcoa_results$vectors.cor)-1)){
    sil <- silhouette(cutree(clustering, i), dist(fossil_pcoa_results$vectors.cor[,1:knee]))
    sils[i] <- summary(sil)$avg.width
}
barplot(sils, names.arg = 1:length(sils))
which.max(sils)

{svg("Silhouette_score.svg", width=14, height=5, pointsize = 10)
barplot(sils, names.arg = 1:length(sils), ylim=c(0, 0.34), xlab="Number of clusters", ylab="Silhouette Score")
dev.off()}

#Diana = 12
clusters <- cutree(clustering, 12)
sort_by(data.frame(names(clusters), fossil_df$Morphology, clusters), clusters)
sum(sort(clusters) == 5)


plot_pcoa <- function(pcoa_results, filename, Color, Shape, color_legend, shape_legend, 
                        axes = c(1, 2), Label=NULL, filter_out=c(), palette=NULL,
                        nudge_x = 0.04, nudge_y=0.02) {
    Color <- Color[!rownames(pcoa_results$vectors.cor) %in% filter_out]
    Shape <- Shape[!rownames(pcoa_results$vectors.cor) %in% filter_out]
    Label <- Label[!rownames(pcoa_results$vectors.cor) %in% filter_out]
    nudge_x <- nudge_x[!rownames(pcoa_results$vectors.cor) %in% filter_out]
    nudge_y <- nudge_y[!rownames(pcoa_results$vectors.cor) %in% filter_out]

    pcoa_results$vectors.cor <- pcoa_results$vectors.cor[!rownames(pcoa_results$vectors.cor) %in% filter_out,]
    p <- ggplot(data = pcoa_results$vectors.cor, aes(x = .data[[paste0("Axis.", axes[1])]], y = .data[[paste0("Axis.", axes[2])]], color=Color, shape=Shape)) +
        geom_point(size = 9, alpha = 1) +
        labs(x = paste("Axis 1 (", round(pcoa_results$values$Rel_corr_eig[axes[1]] * 100, 2), "%)"),
            y = paste("Axis 2 (", round(pcoa_results$values$Rel_corr_eig[axes[2]] * 100, 2), "%)"),
            color = color_legend, shape = shape_legend) +
        theme(axis.text = element_text(size=20),
              axis.title = element_text(size=20,face="bold"),
              legend.title = element_text(size=25), 
              legend.text = element_text(size=15),
              legend.position = "bottom"
              ) +
        guides(
            colour = guide_legend(nrow = 1)
        ) +
        scale_color_manual()
    if (!is.null(Label)){
        p <- p + geom_text_repel(aes(label = Label), size = 7, alpha = 1,
                             nudge_x = nudge_x, nudge_y = nudge_y, 
                             max.overlaps = 7, seed = 67, force = 0)
    }
    print(p)
    ggsave(filename, plot = p, width = 14, height = 10, units = "in")
}
{
    nudge_x <- rep(0.04, length(fossil_df$Morphotype))
    nudge_y <- rep(0.03, length(fossil_df$Morphotype))
    #Solid discontinuous rod filament
    nudge_x[35] <- 0.15
    nudge_y[35] <- 0
    #Off-centered flanged spindle (diad)
    nudge_x[29] <- 0
    nudge_y[29] <- -0.03
    #Appendaged leaf 
    nudge_x[14] <- -0.08
    nudge_y[14] <- 0
    #Small sheathed spheroidal cluster 
    nudge_x[20] <- 0.05
    nudge_y[20] <- 0.06
    #Short filament
    nudge_y[43] <- -0.06
    #Large round sheath
    nudge_y[51] <- -0.03
    #Small hollow spheroid
    nudge_x[7] <- 0.1
    #Pustule-forming spheroid
    nudge_x[6] <- 0.09
    #Large spheroid
    nudge_x[23] <- 0.1
    nudge_y[23] <- 0
    #Long sulfuretum
    nudge_x[19] <- -0.05
    nudge_y[19] <- 0.07
    #Unsheathead clustering
    nudge_x[3] <- 0.09
    #Sheathead clustering colony
    nudge_x[5] <- -0.01
    nudge_y[5] <- -0.10
    #Non-flanged thin spindle
    nudge_x[41] <- 0
    #Flanged spindle
    nudge_x[45] <- -0.03
    #Film spheroids
    nudge_x[39] <- -0.055

    omitted_morphotype <- fossil_df$Morphotype
    omitted_morphotype[c(1, 2, 4, 8:10, 13, 16, 17, 21, 22, 24:28, 31:34, 
                         36:38, 40, 46, 47, 49, 50, 52, 54)] <- NA
    plot_pcoa(fossil_pcoa_results, filename = "clustered_morphospace.svg",
          Color = as.factor(clusters), Shape = NULL,
          color_legend = "Morphotype", shape_legend = NULL,
          axes = c(1,2), filter_out=c(), Label=omitted_morphotype,
          nudge_x = nudge_x, nudge_y = nudge_y)
}
fossil_df$Morphotype



