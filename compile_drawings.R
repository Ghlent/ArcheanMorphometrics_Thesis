library(magick)

setwd("Thesis/Specimens")

# Get all images in order, normal for measurements, pv for cleaner figures
fossils_original <- paste0("Fossils/Original/", sort(list.files("Fossils/Original")))
fossils_certain <- paste0("Fossils/Certain/", sort(list.files("Fossils/Certain")))
fossils_uncertain <- paste0("Fossils/Uncertain/", sort(list.files("Fossils/Uncertain")))
fossils_certain_pv <- paste0("Fossils/Certain_pv/", sort(list.files("Fossils/Certain_pv")))
fossils_uncertain_pv <- paste0("Fossils/Uncertain_pv/", sort(list.files("Fossils/Uncertain_pv")))

pseudo_original <- paste0("Pseudofossils/Original/", sort(list.files("Pseudofossils/Original")))
pseudo_certain <- paste0("Pseudofossils/Certain/", sort(list.files("Pseudofossils/Certain")))
pseudo_uncertain <- paste0("Pseudofossils/Uncertain/", sort(list.files("Pseudofossils/Uncertain")))
pseudo_certain_pv <- paste0("Pseudofossils/Certain_pv/", sort(list.files("Pseudofossils/Certain_pv")))
pseudo_uncertain_pv <- paste0("Pseudofossils/Uncertain_pv/", sort(list.files("Pseudofossils/Uncertain_pv")))

extant_original <- paste0("Extant/Original/", sort(list.files("Extant/Original")))
extant_certain <- paste0("Extant/Certain/", sort(list.files("Extant/Certain")))
extant_uncertain <- paste0("Extant/Uncertain/", sort(list.files("Extant/Uncertain")))
extant_certain_pv <- paste0("Extant/Certain_pv/", sort(list.files("Extant/Certain_pv")))
extant_uncertain_pv <- paste0("Extant/Uncertain_pv/", sort(list.files("Extant/Uncertain_pv")))

# Functions
color_annotation <- function(img, color) {
    px <- image_data(img, channels = "rgba")
    # Find black pixels (R = 0, G = 0, B = 0)
    black <- px[4,,] != as.raw(0)
    # Change black to red (R = 255, G = 0, B = 0)
    px[1,,][black] <- as.raw(color[1])
    px[2,,][black] <- as.raw(color[2])
    px[3,,][black] <- as.raw(color[3])
    # Rebuild and save; alpha remains unchanged
    image_read(px)
}

# Montage original vs annotations
pdf_montage <- function(original, certain, uncertain, file_name) {
    # Values are GRB for some reason
    #cer_color = c(255,0,0)
    #unc_color = c(0,255,0)
    cer_color = c(0,255,0)
    unc_color = c(255,0,0)
    montages <- list()
    for(i in 1:length(original)) {
        og <- image_read(original[i])
        # Prepare certain annotations
        cer <- image_read(certain[i])
        #cer <- image_transparent(cer, "white")
        cer <- color_annotation(cer, cer_color)
        # Prepare uncertain annotations
        unc <- image_read(uncertain[i])
        #unc <- image_transparent(unc, "white")
        unc <- color_annotation(unc, unc_color)
        # Annotate
        annotate <- image_composite(og, cer)
        annotate <- image_composite(annotate, unc)
        montage <- image_montage(c(og, annotate), tile = "1x2", geometry = "800x500+10+10")
        montage <- image_annotate(
            montage, 
            text = paste("Specimen", sub(".*/", "", sub("-1.*", "", original[i]))),
            size = 40,
            color = "black",
            gravity = "north",
            location = "+0+15"
        )
        montages[[i]] <- montage
    }
    # Write images to a PDF file
    image_write(do.call(c, montages), path = paste0(file_name, ".pdf"), format = "pdf")
}

pdf_montage(fossils_original, fossils_certain_pv, fossils_uncertain_pv, "fossil_montage")
pdf_montage(pseudo_original, pseudo_certain_pv, pseudo_uncertain_pv, "pseudofossil_montage")
pdf_montage(extant_original, extant_certain_pv, extant_uncertain_pv, "extant_montage")

# Composite annotations for later measurements
png_composite <- function(certain, uncertain, folder_name) {
    # Values are GRB for some reason
    #cer_color = c(255,0,0)
    #unc_color = c(0,255,0)
    cer_color = c(0,255,0)
    unc_color = c(255,0,0)
    for(i in 1:length(certain)) {
        # Prepare certain annotations
        cer <- image_read(certain[i])
        cer <- image_transparent(cer, "white")
        cer <- color_annotation(cer, cer_color)
        # Prepare uncertain annotations
        unc <- image_read(uncertain[i])
        unc <- image_transparent(unc, "white")
        unc <- color_annotation(unc, unc_color)
        # Annotate
        annotate <- image_composite(image_read(certain[i]), cer)
        annotate <- image_composite(annotate, unc)
        # Write images to a PDF file
        specimen_name <- sub(".*/", "", sub("-3.*", "", certain[i]))
        image_write(annotate, path = paste0(folder_name, specimen_name, ".png"), format = "png")
    }
}

png_composite(fossils_certain, fossils_uncertain, "Fossils/Annotations/")
png_composite(pseudo_certain, pseudo_uncertain, "Pseudofossils/Annotations/")
png_composite(extant_certain, extant_uncertain, "Extant/Annotations/")

# Composite annotations for drawings
png_composite_black <- function(certain, uncertain, folder_name) {
    # Values are GRB for some reason
    for(i in 1:length(certain)) {
        # Prepare certain annotations
        cer <- image_read(certain[i])
        #cer <- image_transparent(cer, "white")
        # Prepare uncertain annotations
        unc <- image_read(uncertain[i])
        #unc <- image_transparent(unc, "white")
        # Annotate
        #annotate <- image_composite(image_read(certain[i]), cer)
        #annotate <- image_composite(annotate, unc)
        annotate <- image_composite(cer, unc, operator="over")
        #annotate <- image_transparent(annotate, "white")
        # Write images to a PDF file
        specimen_name <- sub(".*/", "", sub("-3.*", "", certain[i]))
        image_write(annotate, path = paste0(folder_name, specimen_name, ".png"), format = "png")
    }
}

png_composite_black(fossils_certain_pv, fossils_uncertain_pv, "Fossils/Drawings/")
png_composite_black(pseudo_certain_pv, pseudo_uncertain_pv, "Pseudofossils/Drawings/")
png_composite_black(extant_certain_pv, extant_uncertain_pv, "Extant/Drawings/")
