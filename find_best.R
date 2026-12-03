setwd("Thesis/ML_models")

fold1 <- read.csv("fold1.txt")
fold2 <- read.csv("fold2.txt")
fold3 <- read.csv("fold3.txt")
fold4 <- read.csv("fold4.txt")
fold5 <- read.csv("fold5.txt")

val_acc <- fold1[,ncol(fold1)]

get_max <- function(fold){
    val_acc <- fold[,ncol(fold)]
    val_acc <- sub(" Validation accuracy: ", "", val_acc)
    val_acc <- as.numeric(val_acc)
    max(val_acc)
}
results <- c(get_max(fold1), get_max(fold2), get_max(fold3), get_max(fold4), get_max(fold5))
mean(results)
sd(results)

(55/(55+70+18))^2 + (70/(55+70+18))^2 + (18/(55+70+18))^2
