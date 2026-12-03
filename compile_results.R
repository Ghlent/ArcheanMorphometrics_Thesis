separate_specimens <- function(results){
    nonObjects <- !grepl("Object", results[,1])
    nonEmpty <- results[,1] != ""
    nonTotal <-  results[,1] != "Total"
    specimens <- which(nonObjects & nonEmpty & nonTotal)
    totals <- which(!nonTotal)
    separatedSpecimens <- list()
    for(i in 1:length(specimens)) {
        separatedSpecimens[[i]] <- results[specimens[i]:(totals[i]-1),]
    }
    separatedSpecimens
}
separate_objects <- function(separatedSpecimens, nMeasurements=5){
    separatedSpecimens <- separatedSpecimens
    for(h in 1:length(separatedSpecimens)) {
        specimen <- separatedSpecimens[[h]]
        specimenName <- sub(".png*", "", specimen[1,1])
        objects <- which(specimen[2,] != "")
        separatedObjects <- list()
        for(i in 1:length(objects)) {
            objectName <- specimen[2,objects[i]]
            nSamples = length(which(grepl("Object", specimen[,objects[i]-1])))
            if(nSamples == 0) {nSamples <- nSamples + 1}
            separatedObjects[[i]] <- specimen[4:(4+nSamples-1),(objects[i]-1):(objects[i]+nMeasurements-1)]
            colnames(separatedObjects[[i]]) <- specimen[3, (objects[i]-1):(objects[i]+nMeasurements-1)]
            names(separatedObjects)[i] <- objectName
        }
        separatedSpecimens[[h]] <- separatedObjects
        names(separatedSpecimens)[h] <- specimenName
    }
    separatedSpecimens
}
get_basic_parameter <- function(separatedSpecimens, object, parameter, func, alt_object="") {
    values <- rep(NA, length(separatedSpecimens))
    for(i in 1:length(separatedSpecimens)){
        specimen <- separatedSpecimens[[i]]
        measurements <- specimen[[object]]
        if(sum(!is.na(measurements)) == 0 | sum(measurements != "", na.rm = TRUE) == 0) {
            if(alt_object != "") {
                measurements <- specimen[[alt_object]]
            }
            if(sum(!is.na(measurements)) == 0 | sum(measurements != "", na.rm = TRUE) == 0) {
                next
            }
        }
        samples <- as.numeric(measurements[,parameter])
        if(func == "max") {
            values[i] <- max(samples, na.rm = TRUE)
        }
        else if (func == "min") {
            values[i] <- min(samples, na.rm = TRUE)
        }
        else if (func == "mean") {
            values[i] <- mean(samples, na.rm = TRUE)
        }
    }
    values[is.infinite(values)] <- NA
    values
}
get_total_area <- function(separatedSpecimens) {
    values <- rep(NA, length(separatedSpecimens))
    for(i in 1:length(separatedSpecimens)){
        specimen <- separatedSpecimens[[i]]
        measurements <- specimen[["Total"]]
        if(sum(!is.na(measurements)) == 0 | sum(measurements != "", na.rm = TRUE) == 0) {
            measurements <- specimen[["Cell"]]
            if(sum(!is.na(measurements)) == 0 | sum(measurements != "", na.rm = TRUE) == 0) {
                next
            }
        }
        samples <- as.numeric(measurements[,"Area (pixels^2)"])
        values[i] <- sum(samples, na.rm = TRUE)
    }
    values[is.infinite(values)] <- NA
    values
}
get_circularity <- function(separatedSpecimens, object, func) {
    values <- rep(NA, length(separatedSpecimens))
    for(i in 1:length(separatedSpecimens)){
        specimen <- separatedSpecimens[[i]]
        measurements <- specimen[[object]]
        if(sum(!is.na(measurements)) == 0 | sum(measurements != "", na.rm = TRUE) == 0) {
            next
        }
        perimeter <- as.numeric(measurements[,"Perimeter (pixels)"])
        areas <- as.numeric(measurements[,"Area (pixels^2)"])
        circularity <- 4*pi*areas/(perimeter^2)
        if(func == "max") {
            values[i] <- max(circularity, na.rm = TRUE)
        }
        else if (func == "min") {
            values[i] <- min(circularity, na.rm = TRUE)
        }
    }
    values[is.infinite(values)] <- NA
    values
}
get_aspect_ratio <- function(separatedSpecimens, object, func) {
    values <- rep(NA, length(separatedSpecimens))
    for(i in 1:length(separatedSpecimens)){
        specimen <- separatedSpecimens[[i]]
        measurements <- specimen[[object]]
        if(sum(!is.na(measurements)) == 0 | sum(measurements != "", na.rm = TRUE) == 0) {
            next
        }
        major <- as.numeric(measurements[,"Major Axis (pixels)"])
        minor <- as.numeric(measurements[,"Minor Axis (pixels)"])
        ratio <- major/minor
        if(func == "max") {
            values[i] <- max(ratio, na.rm = TRUE)
        }
        else if (func == "min") {
            values[i] <- min(ratio, na.rm = TRUE)
        }
    }
    values[is.infinite(values)] <- NA
    values
}
add_cells <- function(separatedSpecimens){
    cells <- separatedSpecimens[grepl("_CELL", names(separatedSpecimens))]
    for(i in 1:length(cells)){
        specimen_label <- sub("_CELL*", "", names(cells)[i])
        separatedSpecimens[[specimen_label]]$Cell <- cells[[i]]$Cell
    }
    separatedSpecimens[!grepl("_CELL", names(separatedSpecimens))]
}
organize_dataframe <- function(results, df) {
    separatedSpecimens <- separate_specimens(results)
    separatedSpecimens <- separate_objects(separatedSpecimens)
    separatedSpecimens <- add_cells(separatedSpecimens)
    scales <- setNames(as.numeric(database[,"Scale"]), database[,"Original_specimen_label"])[names(separatedSpecimens)]
    types <- setNames(as.factor(database[,"Type"]), database[,"Original_specimen_label"])[names(separatedSpecimens)]
    morphologies <- setNames(as.factor(database[,"Morphology"]), database[,"Original_specimen_label"])[names(separatedSpecimens)]
    morphotype <- setNames(as.factor(database[,"Morphotype"]), database[,"Original_specimen_label"])[names(separatedSpecimens)]
    df <- data.frame(
        Original_specimen_label = names(separatedSpecimens),
        Scale = scales,
        Type = types,
        Morphology = morphologies,
        Morphotype = morphotype,
        #Min_Envelope_Thickness = get_basic_parameter(separatedSpecimens, "Envelope", "Length (pixels)", "min")/scales,
        #Max_Envelope_Thickness = get_basic_parameter(separatedSpecimens, "Envelope", "Length (pixels)", "max")/scales,
        Min_ExtraEnvelope_Thickness = get_basic_parameter(separatedSpecimens, "Extra_envelope", "Length (pixels)", "min", alt_object = "Envelope")/scales,
        Max_ExtraEnvelope_Thickness = get_basic_parameter(separatedSpecimens, "Extra_envelope", "Length (pixels)", "max", alt_object = "Envelope")/scales,
        Min_Colonial_sheath_Thickness = get_basic_parameter(separatedSpecimens, "Colonial_sheath", "Length (pixels)", "min")/scales,
        Max_Colonial_sheath_Thickness = get_basic_parameter(separatedSpecimens, "Colonial_sheath", "Length (pixels)", "max")/scales,
        Min_Colonial_sheath_WALL_Thickness = get_basic_parameter(separatedSpecimens, "Colonial_sheath_wall", "Length (pixels)", "min")/scales,
        Max_Colonial_sheath_WALL_Thickness = get_basic_parameter(separatedSpecimens, "Colonial_sheath_wall", "Length (pixels)", "max")/scales,
        Min_Cell_Area = get_basic_parameter(separatedSpecimens, "Cell", "Area (pixels^2)", "min")/(scales^2),
        Max_Cell_Area = get_basic_parameter(separatedSpecimens, "Cell", "Area (pixels^2)", "max")/(scales^2),
        Total_Area = get_total_area(separatedSpecimens)/(scales^2),
        Min_Cell_Circularity = get_circularity(separatedSpecimens, "Cell", "min"),
        Max_Cell_Circularity = get_circularity(separatedSpecimens, "Cell", "max"),
        Min_Cell_Aspect_Ratio = get_aspect_ratio(separatedSpecimens, "Cell", "min"),
        Max_Cell_Aspect_Ratio = get_aspect_ratio(separatedSpecimens, "Cell", "max")
    )
    rownames(df) <- df$Original_specimen_label
    df$Min_ExtraEnvelope_Thickness <- log10(df$Min_ExtraEnvelope_Thickness)
    df$Max_ExtraEnvelope_Thickness <- log10(df$Max_ExtraEnvelope_Thickness)
    df$Min_Colonial_sheath_Thickness <- log10(df$Min_Colonial_sheath_Thickness)
    df$Max_Colonial_sheath_Thickness <- log10(df$Max_Colonial_sheath_Thickness)
    df$Min_Colonial_sheath_WALL_Thickness <- log10(df$Min_Colonial_sheath_WALL_Thickness)
    df$Max_Colonial_sheath_WALL_Thickness <- log10(df$Max_Colonial_sheath_WALL_Thickness)
    df$Min_Cell_Area <- log10(df$Min_Cell_Area)
    df$Max_Cell_Area <- log10(df$Max_Cell_Area)
    df$Min_Cell_Aspect_Ratio <- log10(df$Min_Cell_Aspect_Ratio)
    df$Max_Cell_Aspect_Ratio <- log10(df$Max_Cell_Aspect_Ratio)
    df$Total_Area <- log10(df$Total_Area)
    df
}
add_known_unknown <- function(df, database){
    #df$Measurable_Envelope_Thickness <- setNames(as.factor(database[,"Measurable_Envelope_Thickness"]), database[,"Original_specimen_label"])[df$Original_specimen_label]

    df$Colonial_matrix_Presence <- setNames(as.factor(database[,"Colonial_Matrix_Presence"]), database[,"Original_specimen_label"])[df$Original_specimen_label]

    df$Measurable_colonial_wall <- setNames(as.factor(database[,"Measurable_Colonial_Wall"]), database[,"Original_specimen_label"])[df$Original_specimen_label]

    df
}
add_extra_metrics <- function(df, database){
    n_cells <- setNames(as.numeric(database[,"N_cells"]), database[,"Original_specimen_label"])[df$Original_specimen_label]
    df$N_cells <- log10(n_cells)
    
    max_boundary <- setNames(as.numeric(database[,"Max_boundary_dimension"]), database[,"Original_specimen_label"])[df$Original_specimen_label]
    min_boundary <- setNames(as.numeric(database[,"Min_boundary_dimension"]), database[,"Original_specimen_label"])[df$Original_specimen_label]
    df$Boundary_Dimension_Difference <- max_boundary - min_boundary
    df
}
filter_rows <- function(df, database){
    deformation <- setNames(database[,"Deformation_level"], database[,"Original_specimen_label"])[df$Original_specimen_label]
    df <- df[deformation != "High",]
    preserve <- c()
    for(i in 1:nrow(df)) {
        row <- df[i,-c(1,2)]
        if(sum(!is.na(row))>0) {
            preserve <- append(preserve, i)
        }
    }
    df[preserve,]
}
finish_dataframe <- function(results, database){
    df <- organize_dataframe(results, database)
    df <- add_known_unknown(df, database)
    df <- add_extra_metrics(df, database)
    df <- filter_rows(df, database)
    names(df)[names(df) == "Original_specimen_label"] <- "Specimen"
    sort_by(df, df$Specimen)
}

