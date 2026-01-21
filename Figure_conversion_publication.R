#**************************************************************
# by Puneet Talwar
# December 2025
# R 4.1.3
#**************************************************************
# ===================================================================
# Publication-quality image converter for TIFF output
#   - 300 DPI, correct print width (8 cm or 17 cm)
#   - Flattened, no layers
#   - Optional red-green color-blind safe adjustment
#   - Preserves text legibility (6-point text at final size)
# ===================================================================

###### Lines to change [Run the main code first] ##########

setwd("C:/Users/Puneet/Desktop")

convert_to_tiff("tests as GLMs.jpeg","tests as GLMs.tiff", width_cm = 17, 
                dpi = 300, simulate_red_to_magenta = FALSE)

# convert_to_tiff("Figures/Picture.png","Figures/Figure20.tif", width_cm = 17, 
#                 dpi = 300, simulate_red_to_magenta = FALSE)


################ Main code [Run without changing anything] ################


if (!requireNamespace("magick", quietly = TRUE)) install.packages("magick")
library(magick)

cm_to_in  <- function(x_cm) x_cm / 2.54
inch_to_px <- function(inch, dpi) round(inch * dpi)

convert_to_tiff <- function(input_path,
                            output_path,
                            width_cm = 8,
                            dpi = 300,
                            compress = "lzw",
                            simulate_red_to_magenta = FALSE,
                            colorspace = NULL) {
  
  width_in  <- cm_to_in(width_cm)
  width_px  <- inch_to_px(width_in, dpi)
  
  # Read image (handle vector formats by setting density)
  img <- tryCatch(
    image_read(input_path, density = dpi),
    error = function(e) image_read(input_path)
  )
  
  # Flatten (remove alpha / layers)
  img <- image_flatten(img)
  
  # Resize to match target printed width (maintain aspect ratio)
  img <- image_resize(img, paste0(width_px))
  
  # Optional colorspace conversion
  if (!is.null(colorspace))
    img <- image_convert(img, colorspace = colorspace)
  
  # ---------------------------------------------------------------
  # Optional: Red–Green color-blind–safe transformation
  # Replicates Photoshop steps:
  #   1. Copy Red channel → 2. Paste into Blue channel
  #   3. Merge channels to form magenta instead of red
  # ---------------------------------------------------------------
  if (simulate_red_to_magenta) {
    message("Applying red→magenta conversion for color-blind accessibility...")
    red   <- image_channel(img, "red")
    green <- image_channel(img, "green")
    blue  <- image_channel(img, "blue")
    
    # Replace blue channel with red channel (copy-paste analogy)
    blue_replaced <- red
    
    # Recombine to form RGB with red & blue both strong → magenta
    img <- image_combine(c(red, green, blue_replaced), colorspace = "rgb")
  }
  
  # Write TIFF output (flattened, single layer)
  image_write(img, path = output_path,
              format = "tiff", density = dpi, compression = compress)
  
  info <- image_info(img)
  message(sprintf("Wrote '%s' — %d x %d px (%.1f cm wide @ %d DPI)",
                  output_path, info$width, info$height, width_cm, dpi))
  invisible(info)
}

# -------------------------------------------------------------------
# EXAMPLES:
# -------------------------------------------------------------------
# Standard publication image (8 cm wide)
# convert_to_tiff("C:/Users/Puneet/Desktop/Picture.png",
#                 "C:/Users/Puneet/Desktop/Picture_pub_8cm.tif",
#                 width_cm = 8, dpi = 300)

# Full-width figure (17 cm)
# convert_to_tiff("C:/Users/Puneet/Desktop/Figure2.png",
#                 "C:/Users/Puneet/Desktop/Figure2_pub_17cm.tif",
#                 width_cm = 17, dpi = 300)

# Add color-blind–safe conversion:
# convert_to_tiff("C:/Users/Puneet/Desktop/Figure3.png",
#                 "C:/Users/Puneet/Desktop/Figure3_magenta_8cm.tif",
#                 width_cm = 8, dpi = 300, simulate_red_to_magenta = TRUE)
