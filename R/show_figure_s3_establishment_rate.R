#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# GREEEN prairie project
# Show figure ####
# Establishment rate ~ pool size * seeding time
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# Markus Bauer
# 2026-02-12



#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# A Preparation ###############################################################
#++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++



### Packages ###
library(tidyverse)
library(patchwork)

### Start ###
rm(list = setdiff(ls(), c("graph_a", "graph_b", "graph_c", "graph_d")))



#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++
# B Plot #######################################################################
#+++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++++



graph_a / (graph_b + graph_c) +
  plot_layout(guides = "collect") +
  plot_annotation(
    tag_levels = "A", tag_prefix = "", tag_suffix = "",
    theme = theme(legend.position = "bottom")
  ) &
  theme(plot.tag = element_text(size = 10, face = "bold"))

### Save ###
ggsave(
  here::here("outputs", "figures", "figure_s3_300dpi_16x10cm.tiff"),
  dpi = 300, width = 16, height = 10, units = "cm"
)
