### Own literature review
setwd("Thesis")
data <- read.csv2("Collections.csv")
formated_df <- data[, c("Craton", "Depositional_environment_1", "Max_age", "Min_age")]
for(i in 1:nrow(data)){
    formated_df[i,"Formation"] <- data[i, data[i, "Unit_name"]]
}
formated_df$Max_age <- as.numeric(gsub("\\?", "", formated_df$Max_age))
formated_df$Min_age <- as.numeric(gsub("\\?", "", formated_df$Min_age))
formated_df$Depositional_environment_1[grepl("Shallow", formated_df$Depositional_environment_1)] <- "Shallow marine"
formated_df$Depositional_environment_1[grepl("Deep", formated_df$Depositional_environment_1)] <- "Deep marine"
formated_df$Depositional_environment_1[is.na(formated_df$Depositional_environment_1) | formated_df$Depositional_environment_1 == ""]<- "Unknown"
uq_formated_df <- unique(formated_df)
uq_formated_df <- uq_formated_df[!grepl("\\?", uq_formated_df$Formation), ]
st_formated_df <- sort_by(uq_formated_df, list(uq_formated_df$Max_age), decreasing=TRUE)
df <- st_formated_df[!is.na(st_formated_df$Max_age)|!is.na(st_formated_df$Min_age),]
df$Depositional_environment_1 <- as.factor(df$Depositional_environment_1)
df <- df[-1,]

{#png("Formations.png", width=35, height=20, pointsize = 15, res = 300, units = "cm")
svg("Formations.svg", width=14, height=8, pointsize = 15)
colors = as.character(df$Depositional_environment_1)
colors[colors == "Shallow marine"] <- "black"
colors[colors == "Deep marine"] <- "red"
colors[colors == "Freshwater"] <- "blue"
alphas <- 1 - 0.5*((df$Max_age - df$Min_age)/(max(df$Max_age - df$Min_age)))^(1/3)
colors <-  mapply(adjustcolor, col = colors, alpha.f = alphas)
par(mar = c(3, 11.6, 1, 1))
plot(NULL, xlim=c(3600, 2500), ylim=c(0, nrow(df)), main=NULL, xlab=as.expression(bquote(bold("Age (My)"))), ylab="", xaxt = "n", yaxt = "n")
axis(1, at = seq(3600, 2500, by = -100))
axis(2, at = seq(nrow(df), 1, by = -1), labels = df$Formation, las=1, cex.axis = 1)
abline(v=c(3200, 2800))
abline(v=c(3600, 2500), lty=2)
text(x = c(3400, 3005, 2650), y = 0, labels = c("Paleoarchean", "Mesoarchean", "Neoarchean"))
segments(df$Max_age, nrow(df):1, df$Min_age, nrow(df):1, col=colors, lwd=2)
segments(3640, nrow(df):1, 2460, nrow(df):1, lwd = 0.4, col=adjustcolor("black", alpha.f = 0.5))
points(df$Max_age, y = nrow(df):1, type = "p", pch=19, , col=colors, cex=1.5)
points(df$Min_age, y = nrow(df):1, type = "p", pch=19, , col=colors, cex=1.5)
legend("topright", title = as.expression(bquote(atop("", bold(" Depositional environment ")))), legend = c("Shallow marine", "Deep marine", "Fresh water"), col = c("black", "red", "blue"), pch = 16, cex = 1.2, pt.cex = 1.5, title.cex = 1.1)
dev.off()}

### Schopf (2006) morphotypes and collections

ages_morphotypes <- c(3496, 3470, 3465, 3460, 3388, 3320, 3260, 3245, 3240, 3200, 2723, 2600, 2560, 2516)
morphotypes <- c(3, 7, 18, 19, 20, 25, 26, 27, 28, 29, 31, 34, 39, 40)
ages_microbialites <- c(
3470, 3460, 3440, 3400, 3388, 3320, 3316, 3245, 3200, 3048,
2985, 2925, 2850, 2850, 2850, 2800, 2800, 2800, 2772, 2759,
2750, 2742, 2730, 2725, 2725, 2723, 2715, 2715, 2715, 2710,
2700, 2700, 2700, 2700, 2700, 2700, 2700, 2660, 2650, 2650,
2650, 2642, 2600, 2560, 2560
)

count <- 0
for (i in 1:length(morphotypes)) {
    morphotypes[i] <- morphotypes[i] - count
    count <- count + morphotypes[i]
}

hist(ages_morphotypes, xlim=c(3500, 2500), ylim=c(0, 16), breaks = seq(3500, 2500, by = -100), main=NULL,xlab="Age (My)", ylab="Number of collections/morphotypes", xaxt = "n", yaxt = "n")
points(ages_morphotypes, morphotypes, type="o", xlim=c(3500, 2500), pch=19)
hist(ages_microbialites, add=TRUE, col=adjustcolor("red", 0.1))
axis(1, at = seq(3500, 2500, by = -100))
axis(2, at = seq(0, 16, by = 2))
legend(3500, 16, c("microfossil collections", "microbialite collections", "morphotypes"), pch = c(22, 22, 19), pt.bg = c("gray",adjustcolor("red", 0.1), "black"), pt.cex = c(2,2,1),lty=c(NA,NA,1))


### Number of images
ages_images_shopf <- c(3496, 3470, 3465, 3460, 3388, 3320, 3260, 3245, 3240, 3200, 2600, 2560, 2516)
counts_images_shopf <- c(12, 13, 43, 5, 24, 46, 6, 4, 6, 9, 40, 9, 12)
sum(c(12, 13, 43, 5, 24, 46, 6, 4, 6, 9))

hist(rep(ages_images_shopf, times=counts_images_shopf), xlim=c(3500, 2500), ylim=c(0, 80), breaks = seq(3500, 2500, by = -50), main=NULL,xlab="Age (My)", ylab="Number of available images", xaxt = "n", yaxt = "n")
axis(1, at = seq(3500, 2500, by = -100))
axis(2, at = seq(0, 80, by = 4))
abline(v=c(3200, 2800))
text(x = c(3370, 3005, 2650), y = 80, labels = c("Paleoarchean", "Mesoarchean", "Neoarchean"))

legend(3500, 16, c("microfossil collections", "microbialite collections", "morphotypes"), pch = c(22, 22, 19), pt.bg = c("gray",adjustcolor("red", 0.1), "black"), pt.cex = c(2,2,1),lty=c(NA,NA,1))


### Updated microbialite formations
microbialites_dataset <- read.csv2("Thesis/Uni/Microbialites_Data.csv")

length(ages_microbialites)
length(unique(microbialites_dataset[microbialites_dataset$AgeGeologic != "Paleoproterozoic","RockUnit"]))
