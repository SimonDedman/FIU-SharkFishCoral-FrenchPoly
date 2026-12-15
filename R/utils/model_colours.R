# model_colours.R
# The two model colours, defined ONCE for every figure that colours by model (R/14 Fig. 2A, R/18 Fig. S43,
# R/07b Figs. S41 and S42, R/22 Fig. S44, and the diagnostic plot in R/05b).
#
# Simon, 2026-12-15: "those shades of red and green are terrible for colourblind people"; he chose variant C of
# FigS44_colour_variants_DRAFT.png as it looked in the deuteranopia view ("deuteranopia C please").
# MEASURED 2026-12-15: colorspace::deutan(c("#DDAA33", "#004488")) gives the two values below (Paul Tol's
# high-contrast yellow and blue, as seen with deuteranopia). Under deutan, protan, and greyscale simulation they
# stay apart: greys #B6B6B6 and #424242.
# Until 2026-12-15 the pair was red #F8766D and green #1B9E77. Purple and orange are kept free for the sign of a
# slope in Fig. 2B.
TD_COL <- "#CCB739" # top-down model: yellow
BU_COL <- "#004087" # bottom-up model: dark blue
