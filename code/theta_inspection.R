

# Clear workspace
rm(list = ls())

# Setup
################################################################################

# Packages
library(tidyverse)

# Directories
datadir <- "data"
plotdir <- "figures"

# Read data
data <- readxl::read_excel("data/free_etal_2019/TableS3_all_stocks_msy_change_stats.xlsx") %>% 
  janitor::clean_names("snake") %>% 
  mutate(sst_influence_significance=stringr::str_to_sentence(sst_influence_significance) %>% 
           factor(., levels=c("Negative", "None", "Positive"))) %>% 
  # perc change
  mutate(prop=exp(sst_influence_significance*1))

exp(0.1)

exp(x) = 1.1

# Plot data
################################################################################

# Theme
my_theme <-  theme(axis.text=element_text(size=8),
                   axis.title=element_text(size=9),
                   legend.text=element_text(size=8),
                   legend.title=element_text(size=9),
                   strip.text=element_text(size=8),
                   plot.title=element_text(size=9),
                   # Gridlines
                   panel.grid.major = element_blank(), 
                   panel.grid.minor = element_blank(),
                   panel.background = element_blank(), 
                   axis.line = element_line(colour = "black"),
                   # Legend
                   legend.key = element_rect(fill = NA, color=NA),
                   legend.background = element_rect(fill=alpha('blue', 0)))

# Plot data
g <- ggplot(data, aes(y=reorder(stock_id, desc(sst_influence)), 
                 x=sst_influence, 
                 color=sst_influence_significance)) +
  geom_point() +
  # Overlay sig for vis
  geom_point(data=data %>% filter(sst_influence_significance!="None")) +
  # Labels
  labs(y="Stock", x="Warming effect (θ)") +
  scale_x_continuous(breaks=seq(-1, 1, 0.1)) +
  # Legend
  scale_color_manual(name="Significance", values=c("red", "grey80", "blue")) +
  # Reference line
  geom_vline(xintercept = 0, linetype="solid") +
  geom_vline(xintercept = c(-0.1, 0.1), linetype="dashed") +
  # Theme
  theme_bw() + my_theme +
  theme(axis.text.y=element_blank(),
        legend.position = c(0.8, 0.9),
        legend.key.size = unit(0.3, "cm"))
g

# Export
ggsave(g, filename=file.path(plotdir, "FigX_theta_categorization.png"),
       width=3.5, height=5.5, units="in", dpi=600)
