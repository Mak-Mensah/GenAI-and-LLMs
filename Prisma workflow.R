
######################################################################
## PRISMA 2020 FLOW DIAGRAM
## Systematic review: Land-use change and soil organic carbon (SOC)
##
## REVISED AND CORRECTED VERSION
##
## - Corrected malformed side_boxes data.frame()
## - Larger, more readable text throughout
## - Expanded figure dimensions
## - Wider and taller boxes
## - Improved spacing and contrast
## - Coloured identification, screening, eligibility and inclusion boxes
## - Separate full-text exclusion reasons
## - High-resolution PNG and vector PDF exports
## - Optional SVG export
## - PRISMA count validation
######################################################################


# ------------------------------------------------------------
# 1. PACKAGES
# ------------------------------------------------------------

required_packages <- c("ggplot2", "grid")

missing_packages <- required_packages[
  !vapply(
    required_packages,
    requireNamespace,
    logical(1),
    quietly = TRUE
  )
]

if (length(missing_packages) > 0) {
  install.packages(missing_packages)
}

library(ggplot2)
library(grid)


# ------------------------------------------------------------
# 2. PRISMA COUNTS
# ------------------------------------------------------------

# Records identified from databases
N_WOS <- 140
N_GOOGLE_SCHOLAR <- 257
N_SCOPUS <- 88

N_IDENTIFIED <- N_WOS + N_GOOGLE_SCHOLAR + N_SCOPUS

# Provisional assumptions: replace with actual screening-log values
N_DUPLICATES <- 25
N_NOT_RETRIEVED <- 0

# Publications in the supplied extraction dataset
N_INCLUDED_REPORTS <- 7

# Full-text exclusions retained from previous screening data
N_FULLTEXT_EXCLUDED <- 257

# Extracted effect-size observations
N_OBSERVATIONS <- 50


# ------------------------------------------------------------
# 3. DERIVED PRISMA COUNTS
# ------------------------------------------------------------

N_SCREENED <- N_IDENTIFIED - N_DUPLICATES

N_REPORTS_SOUGHT <- (
  N_FULLTEXT_EXCLUDED +
    N_INCLUDED_REPORTS +
    N_NOT_RETRIEVED
)

N_RECORDS_EXCLUDED <- N_SCREENED - N_REPORTS_SOUGHT

N_REPORTS_ASSESSED <- N_REPORTS_SOUGHT - N_NOT_RETRIEVED

N_INCLUDED_STUDIES <- N_INCLUDED_REPORTS


# ------------------------------------------------------------
# 4. COUNT VALIDATION
# ------------------------------------------------------------

stopifnot(
  N_IDENTIFIED == 485,
  N_SCREENED == 460,
  N_RECORDS_EXCLUDED >= 0,
  N_REPORTS_SOUGHT == 264,
  N_REPORTS_ASSESSED == 264,
  N_FULLTEXT_EXCLUDED == 257,
  N_INCLUDED_REPORTS == 7,
  N_OBSERVATIONS == 50
)

# Full-text exclusion categories
exclusion_counts <- c(
  Modelling_studies = 100,
  Review_articles = 67,
  No_organic_carbon_fraction = 71,
  No_arable_field_control = 9,
  Pot_incubation_studies = 7,
  No_variability_measures = 3
)

stopifnot(
  sum(exclusion_counts) == N_FULLTEXT_EXCLUDED
)

# Verify identification and screening arithmetic
stopifnot(
  N_IDENTIFIED - N_DUPLICATES == N_SCREENED,
  N_SCREENED - N_RECORDS_EXCLUDED == N_REPORTS_SOUGHT,
  N_REPORTS_SOUGHT - N_NOT_RETRIEVED == N_REPORTS_ASSESSED,
  N_REPORTS_ASSESSED - N_FULLTEXT_EXCLUDED == N_INCLUDED_REPORTS
)


# ------------------------------------------------------------
# 5. PRINT COUNT SUMMARY
# ------------------------------------------------------------

cat("\n")
cat("====================================================\n")
cat("PRISMA 2020 COUNT SUMMARY\n")
cat("====================================================\n")

cat("Records identified:                  ", N_IDENTIFIED, "\n")
cat("  Web of Science:                    ", N_WOS, "\n")
cat("  Google Scholar:                    ", N_GOOGLE_SCHOLAR, "\n")
cat("  Scopus:                            ", N_SCOPUS, "\n")
cat("Duplicates removed:                  ", N_DUPLICATES, "\n")
cat("Records screened:                    ", N_SCREENED, "\n")
cat("Records excluded:                    ", N_RECORDS_EXCLUDED, "\n")
cat("Reports sought for retrieval:        ", N_REPORTS_SOUGHT, "\n")
cat("Reports not retrieved:               ", N_NOT_RETRIEVED, "\n")
cat("Reports assessed for eligibility:    ", N_REPORTS_ASSESSED, "\n")
cat("Reports excluded:                    ", N_FULLTEXT_EXCLUDED, "\n")
cat("Studies/publications included:       ", N_INCLUDED_STUDIES, "\n")
cat("Effect-size observations extracted:  ", N_OBSERVATIONS, "\n")

cat("====================================================\n\n")


# ------------------------------------------------------------
# 6. COLOUR PALETTE
# ------------------------------------------------------------

palette <- list(
  
  identification_fill = "#DCEAF7",
  identification_line = "#24618A",
  
  screening_fill = "#DDF1ED",
  screening_line = "#187B70",
  
  retrieval_fill = "#FFF0CC",
  retrieval_line = "#B7791F",
  
  eligibility_fill = "#EAE3F5",
  eligibility_line = "#70549A",
  
  included_fill = "#DDEEDC",
  included_line = "#397548",
  
  excluded_fill = "#FCE3E0",
  excluded_line = "#B94A48",
  
  text = "#172B3A",
  secondary_text = "#34495E",
  arrow = "#34495E"
)


# ------------------------------------------------------------
# 7. MAIN FLOWCHART BOXES
# ------------------------------------------------------------

main_boxes <- data.frame(
  
  id = c(
    "identified",
    "screened",
    "sought",
    "assessed",
    "included"
  ),
  
  xmin = 0.8,
  xmax = 10.2,
  
  ymin = c(
    18.0,
    14.2,
    10.4,
    6.6,
    2.2
  ),
  
  ymax = c(
    21.0,
    17.2,
    13.4,
    9.6,
    5.2
  ),
  
  fill = c(
    palette$identification_fill,
    palette$screening_fill,
    palette$retrieval_fill,
    palette$eligibility_fill,
    palette$included_fill
  ),
  
  border = c(
    palette$identification_line,
    palette$screening_line,
    palette$retrieval_line,
    palette$eligibility_line,
    palette$included_line
  ),
  
  label = c(
    
    paste0(
      "Records identified from databases\n",
      "Web of Science (n = ", N_WOS, ")  |  ",
      "Scopus (n = ", N_SCOPUS, ")\n",
      "Google Scholar (n = ", N_GOOGLE_SCHOLAR, ")\n",
      "Total records identified (n = ", N_IDENTIFIED, ")"
    ),
    
    paste0(
      "Records screened\n",
      "(n = ", N_SCREENED, ")"
    ),
    
    paste0(
      "Reports sought for retrieval\n",
      "(n = ", N_REPORTS_SOUGHT, ")"
    ),
    
    paste0(
      "Reports assessed for eligibility\n",
      "(n = ", N_REPORTS_ASSESSED, ")"
    ),
    
    paste0(
      "Studies/publications included in review (n = ",
      N_INCLUDED_STUDIES, ")\n",
      "Effect-size observations extracted (n = ",
      N_OBSERVATIONS, ")"
    )
  ),
  
  stringsAsFactors = FALSE
)

main_boxes$center_x <- (
  main_boxes$xmin + main_boxes$xmax
) / 2

main_boxes$center_y <- (
  main_boxes$ymin + main_boxes$ymax
) / 2


# ------------------------------------------------------------
# 8. SIDE EXCLUSION BOXES
# ------------------------------------------------------------

# CORRECTED:
# stringsAsFactors is now an argument of data.frame(),
# not part of the label vector.

side_boxes <- data.frame(
  
  id = c(
    "duplicates",
    "records_excluded",
    "not_retrieved"
  ),
  
  xmin = 12.0,
  xmax = 19.2,
  
  ymin = c(
    18.45,
    14.65,
    10.85
  ),
  
  ymax = c(
    20.55,
    16.75,
    12.95
  ),
  
  fill = palette$excluded_fill,
  border = palette$excluded_line,
  
  label = c(
    
    paste0(
      "Duplicate records removed\n",
      "(n = ", N_DUPLICATES, ")"
    ),
    
    paste0(
      "Records excluded at title/abstract\n",
      "screening (n = ", N_RECORDS_EXCLUDED, ")"
    ),
    
    paste0(
      "Reports not retrieved\n",
      "(n = ", N_NOT_RETRIEVED, ")"
    )
  ),
  
  stringsAsFactors = FALSE
)

side_boxes$center_x <- (
  side_boxes$xmin + side_boxes$xmax
) / 2

side_boxes$center_y <- (
  side_boxes$ymin + side_boxes$ymax
) / 2


# ------------------------------------------------------------
# 9. FULL-TEXT EXCLUSION BOX
# ------------------------------------------------------------

fulltext_box <- data.frame(
  
  xmin = 12.0,
  xmax = 19.2,
  
  ymin = 5.8,
  ymax = 10.4,
  
  fill = palette$excluded_fill,
  border = palette$excluded_line,
  
  label = paste0(
    "Reports excluded (n = ", N_FULLTEXT_EXCLUDED, ")\n",
    "Modelling studies (n = 100)\n",
    "Review articles (n = 67)\n",
    "No organic carbon fraction measured (n = 71)\n",
    "No arable field control (n = 9)\n",
    "Pot/incubation studies (n = 7)\n",
    "No variability measures (n = 3)"
  ),
  
  stringsAsFactors = FALSE
)

fulltext_box$center_x <- (
  fulltext_box$xmin + fulltext_box$xmax
) / 2

fulltext_box$center_y <- (
  fulltext_box$ymin + fulltext_box$ymax
) / 2


# ------------------------------------------------------------
# 10. MAIN VERTICAL ARROWS
# ------------------------------------------------------------

vertical_arrows <- data.frame(
  
  x = rep(5.5, 4),
  
  xend = rep(5.5, 4),
  
  y = c(
    18.0,
    14.2,
    10.4,
    6.6
  ),
  
  yend = c(
    17.2,
    13.4,
    9.6,
    5.2
  )
)


# ------------------------------------------------------------
# 11. HORIZONTAL EXCLUSION ARROWS
# ------------------------------------------------------------

horizontal_arrows <- data.frame(
  
  x = rep(10.2, 4),
  
  xend = rep(12.0, 4),
  
  y = c(
    19.5,
    15.7,
    11.9,
    8.1
  ),
  
  yend = c(
    19.5,
    15.7,
    11.9,
    8.1
  )
)


# ------------------------------------------------------------
# 12. CREATE PRISMA FLOW DIAGRAM
# ------------------------------------------------------------

p <- ggplot() +
  
  # Main flowchart boxes
  geom_rect(
    data = main_boxes,
    
    aes(
      xmin = xmin,
      xmax = xmax,
      ymin = ymin,
      ymax = ymax,
      fill = fill,
      colour = border
    ),
    
    linewidth = 1.2
  ) +
  
  # Side exclusion boxes
  geom_rect(
    data = side_boxes,
    
    aes(
      xmin = xmin,
      xmax = xmax,
      ymin = ymin,
      ymax = ymax,
      fill = fill,
      colour = border
    ),
    
    linewidth = 1.2
  ) +
  
  # Full-text exclusion box
  geom_rect(
    data = fulltext_box,
    
    aes(
      xmin = xmin,
      xmax = xmax,
      ymin = ymin,
      ymax = ymax,
      fill = fill,
      colour = border
    ),
    
    linewidth = 1.2
  ) +
  
  # Main vertical arrows
  geom_segment(
    data = vertical_arrows,
    
    aes(
      x = x,
      y = y,
      xend = xend,
      yend = yend
    ),
    
    colour = palette$arrow,
    
    linewidth = 1.0,
    
    arrow = grid::arrow(
      length = grid::unit(0.28, "cm"),
      type = "closed"
    )
  ) +
  
  # Horizontal arrows to exclusion boxes
  geom_segment(
    data = horizontal_arrows,
    
    aes(
      x = x,
      y = y,
      xend = xend,
      yend = yend
    ),
    
    colour = palette$arrow,
    
    linewidth = 1.0,
    
    arrow = grid::arrow(
      length = grid::unit(0.28, "cm"),
      type = "closed"
    )
  ) +
  
  # Main box text
  geom_text(
    data = main_boxes,
    
    aes(
      x = center_x,
      y = center_y,
      label = label
    ),
    
    colour = palette$text,
    
    size = 5.2,
    
    fontface = "bold",
    
    lineheight = 1.05,
    
    family = "sans"
  ) +
  
  # Side exclusion box text
  geom_text(
    data = side_boxes,
    
    aes(
      x = center_x,
      y = center_y,
      label = label
    ),
    
    colour = palette$text,
    
    size = 4.7,
    
    fontface = "bold",
    
    lineheight = 1.08,
    
    family = "sans"
  ) +
  
  # Full-text exclusion details
  geom_text(
    data = fulltext_box,
    
    aes(
      x = center_x,
      y = center_y,
      label = label
    ),
    
    colour = palette$text,
    
    size = 4.4,
    
    fontface = "bold",
    
    lineheight = 1.12,
    
    family = "sans"
  ) +
  
  # Main title
  annotate(
    "text",
    
    x = 10,
    y = 22.65,
    
    label = "PRISMA 2020 FLOW DIAGRAM",
    
    size = 7.5,
    
    fontface = "bold",
    
    colour = palette$text,
    
    family = "sans"
  ) +
  
  # Subtitle
  annotate(
    "text",
    
    x = 10,
    y = 22.0,
    
    label = paste(
      "Study selection for the systematic review of",
      "land-use change and soil organic carbon"
    ),
    
    size = 4.8,
    
    colour = palette$secondary_text,
    
    family = "sans"
  ) +
  
  # Provisional assumptions and data note
  annotate(
    "text",
    
    x = 0.8,
    y = 0.85,
    
    label = paste0(
      "Note: Duplicate removal (n = ", N_DUPLICATES,
      ") and reports not retrieved (n = ", N_NOT_RETRIEVED,
      ") are provisional assumptions. ",
      "The included publications and extracted observations ",
      "are based on the supplied dataset."
    ),
    
    hjust = 0,
    
    size = 3.4,
    
    colour = palette$secondary_text,
    
    family = "sans"
  ) +
  
  # Fill and border colours
  scale_fill_identity() +
  
  scale_colour_identity() +
  
  # Coordinate system
  coord_cartesian(
    xlim = c(0, 20),
    ylim = c(0, 23.5),
    expand = FALSE,
    clip = "off"
  ) +
  
  # Publication-ready theme
  theme_void(base_family = "sans") +
  
  theme(
    
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    
    panel.background = element_rect(
      fill = "white",
      colour = NA
    ),
    
    plot.margin = margin(
      t = 20,
      r = 25,
      b = 20,
      l = 25,
      unit = "pt"
    )
  )


# ------------------------------------------------------------
# 13. DISPLAY DIAGRAM
# ------------------------------------------------------------

print(p)


# ------------------------------------------------------------
# 14. EXPORT DIRECTORY
# ------------------------------------------------------------

output_directory <- "PRISMA_publication_outputs"

if (!dir.exists(output_directory)) {
  
  dir.create(
    output_directory,
    recursive = TRUE
  )
  
}


# ------------------------------------------------------------
# 15. EXPORT HIGH-RESOLUTION PNG
# ------------------------------------------------------------

ggsave(
  
  filename = file.path(
    output_directory,
    "PRISMA_2020_SOC_flow_diagram.png"
  ),
  
  plot = p,
  
  width = 18,
  
  height = 16,
  
  units = "in",
  
  dpi = 600,
  
  bg = "white"
)


# ------------------------------------------------------------
# 16. EXPORT VECTOR PDF
# ------------------------------------------------------------

ggsave(
  
  filename = file.path(
    output_directory,
    "PRISMA_2020_SOC_flow_diagram.pdf"
  ),
  
  plot = p,
  
  width = 18,
  
  height = 16,
  
  units = "in",
  
  device = grDevices::pdf,
  
  bg = "white"
)


# ------------------------------------------------------------
# 17. OPTIONAL SVG EXPORT
# ------------------------------------------------------------

if (requireNamespace("svglite", quietly = TRUE)) {
  
  ggsave(
    
    filename = file.path(
      output_directory,
      "PRISMA_2020_SOC_flow_diagram.svg"
    ),
    
    plot = p,
    
    width = 18,
    
    height = 16,
    
    units = "in",
    
    device = svglite::svglite,
    
    bg = "white"
  )
  
} else {
  
  message(
    "SVG not exported. Install svglite with ",
    "install.packages('svglite') ",
    "if you also need an SVG version."
  )
  
}


# ------------------------------------------------------------
# 18. COMPLETION MESSAGE
# ------------------------------------------------------------

cat("\n")

cat("====================================================\n")
cat("PRISMA DIAGRAM SUCCESSFULLY EXPORTED\n")
cat("====================================================\n")

cat(
  "Output directory: ",
  normalizePath(output_directory),
  "\n"
)

cat("PNG: 600 dpi\n")
cat("PDF: Vector format\n")
cat("SVG: Exported if svglite is installed\n")

cat("====================================================\n")
