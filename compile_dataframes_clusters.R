library(ape)
library(cluster)

source("Uni/compile_results.R")

database <- read.csv("Database.csv")

fossil_results <- read.csv2("Specimens/Fossils/results3.csv", header=FALSE)
fossil_df <- finish_dataframe(fossil_results, database)
#nrow(fossil_df)
#nrow(fossil_df[fossil_df$Morphology == "Sheath",])

extant_results <- read.csv2("Specimens/Extant/results3.csv", header=FALSE)
extant_df <- finish_dataframe(extant_results, database)
#nrow(extant_df)
#nrow(extant_df[extant_df$Morphology == "Irregular",])

pseudo_results <- read.csv2("Specimens/Pseudofossils/results3.csv", header=FALSE)
pseudo_df <- finish_dataframe(pseudo_results, database)
#nrow(pseudo_df[pseudo_df$Morphology == "Irregular",])
#nrow(pseudo_df)

compiled_df <- rbind(fossil_df, extant_df, pseudo_df)
nrow(compiled_df)

# PCoA with all of them
filter_out <- c("Specimen", "Scale", "Type", "Morphology, Morphotype")
#dissimilarity <- daisy(compiled_df[,!colnames(compiled_df) %in% filter_out], "gower", type = list(symm = c("Colonial_matrix_Presence")))#, "Measurable_colonial_wall")))
filtered_compiled <- compiled_df[!compiled_df$Specimen %in% c("Wacey18_03c", "Buick90_05h1"), ]

# For biogenicity
dissimilarity <- daisy(filtered_compiled[,!colnames(filtered_compiled) %in% filter_out], "gower", type = list(symm = c("Colonial_matrix_Presence", "Measurable_colonial_wall")))
pcoa_results <- pcoa(dissimilarity, "lingoes")

# Clustering analyses
fossil_dissimilarity <- daisy(fossil_df[,!colnames(fossil_df) %in% filter_out], "gower", type = list(symm = c("Colonial_matrix_Presence", "Measurable_colonial_wall")))
fossil_pcoa_results <- pcoa(fossil_dissimilarity, "lingoes")
