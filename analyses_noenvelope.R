setwd("Thesis")

library(mgcv)
library(ape)
library(cluster)
library(randomForest)

source("Uni/compile_dataframes_clusters.R")

colnames(compiled_df)

filter_out <- c("Specimen", "Scale", "Type", "Morphology, Morphotype", "Min_ExtraEnvelope_Thickness", "Max_ExtraEnvelope_Thickness", "Min_Colonial_sheath_WALL_Thickness", "Max_Colonial_sheath_WALL_Thickness", "Measurable_colonial_wall")
filtered_compiled <- compiled_df[!compiled_df$Specimen %in% c("Wacey18_03c", "Buick90_05h1"), ]

dissimilarity <- daisy(filtered_compiled[,!colnames(filtered_compiled) %in% filter_out], "gower", type = list(symm = c("Colonial_matrix_Presence")))
pcoa_results <- pcoa(dissimilarity, "lingoes")

## Functions
model_formulas <- function(max_axes, n_classes=3){
    print(paste("Variance contained at", max_axes, "axes: ", pcoa_results$values$Cum_corr_eig[max_axes]))
    axes <- paste0("Axis.", 1:max_axes)
    smooth_predictors <- paste0("s(", axes, ")")
    base_formula <- reformulate(smooth_predictors, response = "Type_num")
    formula_list <- c(list(base_formula), rep(list(reformulate(smooth_predictors)), n_classes - 2))
    formula_list
}

accuracy_measurement <- function(model, data){
    preds <- predict(model, data = data, type = "response")
    choices <- apply(preds, 1, which.max) - 1
    fossil_choices <- choices[names(choices) %in% fossil_df$Specimen]
    extant_choices <- choices[names(choices) %in% extant_df$Specimen]
    pseudo_choices <- choices[names(choices) %in% pseudo_df$Specimen]
    fossil_correct <- data[data$Type == "Fossil", "Type_num"]
    extant_correct <- data[data$Type == "Extant", "Type_num"]
    pseudo_correct <- data[data$Type == "Pseudofossil", "Type_num"]
    list(Overall = mean(choices == data[,"Type_num"]),
         Fossil = mean(fossil_choices == fossil_correct),
         Pseudo = mean(pseudo_choices == pseudo_correct),
         Extant = mean(extant_choices == extant_correct)
    )
}

pcoa_df <- data.frame(
  Type = filtered_compiled$Type,
  pcoa_results$vectors.cor
)
pcoa_df$Type_num <- as.numeric(as.factor(pcoa_df$Type)) - 1
max_axes <- 10
n_classes <- 3
models <- list()
for(i in 1:max_axes){
    type_regression <- gam(model_formulas(i), family = multinom(K = n_classes - 1), data=pcoa_df)
    models[[i]] <- type_regression
    print(summary(type_regression))
}
max_axes <- length(models)

#Anova => Best model is 8 axes
anova(models[[1]], models[[2]], models[[3]],
      models[[4]], models[[5]], test="F")

#AIC => Best model is 8 axes
AIC(models[[1]], models[[2]], models[[3]],
    models[[4]], models[[5]])

#Accuracy
overall_accuracy <- list()
fossil_accuracy <- list()
extant_accuracy <- list()
pseudo_accuracy <- list()
for(i in 1:length(models)){
    accuracies <- accuracy_measurement(models[[i]], pcoa_df)
    overall_accuracy[[i]] <- accuracies[["Overall"]]
    fossil_accuracy[[i]] <- accuracies[["Fossil"]]
    extant_accuracy[[i]] <- accuracies[["Extant"]]
    pseudo_accuracy[[i]] <- accuracies[["Pseudo"]]
}
overall_accuracy
fossil_accuracy
extant_accuracy
pseudo_accuracy

### Problematic specimens
b_model_predictions <- predict(models[[max_axes]], data = pcoa_df, type = "response")
b_model_predictions <- round(b_model_predictions*100, 2)
b_model_predictions <- as.data.frame(b_model_predictions)
colnames(b_model_predictions) <- c("Extant", "Fossil", "Pseudo")
fossil_predictions <- b_model_predictions[pcoa_df$Type == "Fossil",]
sort_by(fossil_predictions, fossil_predictions$Fossil)
pseudo_predictions <- b_model_predictions[pcoa_df$Type == "Pseudofossil",]
sort_by(pseudo_predictions, pseudo_predictions$Pseudo)
extant_predictions <- b_model_predictions[pcoa_df$Type == "Extant",]

### Random model test
label_permuted_accuracies <- list()
permutations <- 1000
set.seed(67)
for(i in 1:permutations){
    fake_pcoa_df <- data.frame(
        Type = sample(filtered_compiled$Type, length(filtered_compiled$Type)),
        pcoa_results$vectors.cor
    )
    fake_pcoa_df$Type_num <- as.numeric(as.factor(fake_pcoa_df$Type)) - 1
    label_permuted_accuracies[[i]] <- tryCatch({
        accuracy_measurement(gam(model_formulas(max_axes), family = multinom(K = n_classes - 1), data=fake_pcoa_df, select=FALSE), fake_pcoa_df)
    }, error = function(e) NA)
}

distribution <- function(type, emp_val){
    values <- unlist(sapply(label_permuted_accuracies, "[", type))
    values <- na.omit(values)
    hist(values)
    print(paste0("Distribution mean: ", mean(values)))
    print(paste0("Distribution Lower Bound: ", quantile(values, 0.025)))
    print(paste0("Distribution Upper Bound: ", quantile(values, 0.975)))
    print((sum(values >= emp_val)+1)/(length(values)+1))
}

distribution("Overall", overall_accuracy[[max_axes]])
distribution("Fossil", fossil_accuracy[[max_axes]])
distribution("Pseudo", pseudo_accuracy[[max_axes]])
distribution("Extant", extant_accuracy[[max_axes]])


### Random forest
pcoa_df <- data.frame(
  Type = filtered_compiled$Type,
  pcoa_results$vectors.cor
)
set.seed(67)
rforest_model <- randomForest(Type ~ Axis.1 + Axis.2 + Axis.3 +
                                     Axis.4 + Axis.5 + Axis.6, data=pcoa_df, ntree=10000)
rforest_model


### Clustering
# Clustering analyses
fossil_dissimilarity <- daisy(fossil_df[,!colnames(fossil_df) %in% filter_out], "gower", type = list(symm = c("Colonial_matrix_Presence")))
fossil_pcoa_results <- pcoa(fossil_dissimilarity, "lingoes")
barplot(fossil_pcoa_results$values$Corr_eig, names.arg = 1:length(fossil_pcoa_results$values$Corr_eig))
knee <- 10
fossil_pcoa_results$values$Cum_corr_eig[knee]
#clustering <- diana(fossil_pcoa_results$vectors.cor[,1:knee])
clustering <- agnes(fossil_pcoa_results$vectors.cor[,1:knee], method="ward")
clustering$order.lab <- fossil_df[clustering$order.lab, "Morphotype"]
clustering <- as.hclust(clustering)
dend <- as.dendrogram(clustering)
{svg("Noenvelope_Dendrogram.svg", width=12, height=10, pointsize = 10)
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
#Diana = 31 (0.33982367) followed by 10 (0.33760286)
clusters <- cutree(clustering, 10)
sort_by(data.frame(names(clusters), fossil_df$Morphology, clusters), clusters)
sum(sort(clusters) == 5)
