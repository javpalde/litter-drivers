# Open needed libraries ----

library(dplyr)
library(tibble)
library(readxl)
library(ape)
library(cluster)
library(ggplot2)
library(ggrepel)
library(ggpubr)



# Data loading ----


## Drivers ----

drivers <- read_excel(
  "data/data_drivers.xlsx",
  sheet = "mechanisms"
)


naming <- drivers[, 1]

type <- drivers[, 2]

effect <- drivers[, 3]

category <- drivers[, 4]


drivers[] <- lapply(
  drivers, 
  function(x) {
    factor(
      x,
      levels = c(-1,0,1), 
      ordered = TRUE)
  })


drivers[, 1] <- naming

drivers[, 2] <- type

drivers[, 3] <- effect

drivers[, 4] <- category


## Gaps ----

gaps <- read_excel(
  "data/data_drivers.xlsx",
  sheet = "gaps"
)

gaps <- gaps[ ,-13]

gaps_naming <- gaps[, 1]

gaps_type <- gaps[, 2]

gaps_effect <- gaps[, 3]

gaps_0_1 <- gaps[, c(4, 5, 6)]

gaps_0_1[] <- lapply(
  gaps_0_1, 
  function(x) {
    factor(
      x,
      levels = c(0,1), 
      ordered = TRUE)
  })

gaps_3 <- gaps[, c(7:12)]

gaps_3[] <- lapply(
  gaps_3, 
  function(x) {
    factor(
      x,
      levels = c(-1, 0,1), 
      ordered = TRUE)
  })

gaps <- tibble(
  gaps_naming,
  gaps_type,
  gaps_effect,
  gaps_0_1,
  gaps_3
)



# PCoA drivers ----

gower_drivers <- daisy(
  drivers[, -c(1:4)],
  metric = "gower"
)

pcoa_drivers <- pcoa(
  gower_drivers
)

biplot.pcoa(
  pcoa_drivers
)



# PCoA gaps drivers ----

gower_gaps <- daisy(
  gaps[, -c(1:3)],
  metric = "gower"
)

pcoa_gaps <- pcoa(
  gower_gaps
)

biplot.pcoa(
  pcoa_gaps
)



# Figure 1 ----


## Opening data ----

n_papers <- read_excel(
  "data/data_drivers.xlsx",
  sheet = "cumulative"
)


### Figure 1a ----

fig_1_years <-
  c("1950", "", "1960", "", "1970", "", "1980", "", 
    "1990", "", "2000", "", "2010", "", "2020", "2025")

fig_1_n <- 
  c("0", "", "1000", "", "2000", "", "3000", "",
    "4000", "", "5000", "", "6000", "")


fig_1a <- ggplot(
  data = n_papers,
  aes(x = year, y = cumulative)
)

fig_1a <- fig_1a +
  geom_line() +
  geom_vline(
    xintercept = 2011,
    linetype = "dashed"
  ) +
  annotate(
    "text",
    x = 2016,
    y = 6100,
    label = " 2011"
  ) +
  scale_x_continuous(
    breaks = seq(1950, 2025, by = 5),
    labels = fig_1_years,
    limits = c(1950, 2026),
    expand = c(0, 0)
  ) +
  xlab(
    "Year"
  ) +
  scale_y_continuous(
    breaks = seq(0, 6500, by = 500),
    labels = fig_1_n,
    limits = c(-50, 6600),
    expand = c(0, 0)
  ) +
  ylab(
    "Number of publications"
  ) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(angle = -50, vjust = 1, hjust = 0)
  )



### Figure 1b ----


#### Build data ----

earth_water <- tibble(
  type = c(rep("Terrestrial", 266), rep("Aquatic", 57))
)

colour_type = c("#1399C0", "#522201")


#### Actual figure 1b ----

fig_1b <- ggplot(
  data = earth_water,
  aes(x = type, fill = type)
)

fig_1b <- fig_1b +
  geom_bar(
    width = 0.4
  ) +
  scale_fill_manual(
    values = colour_type
  ) +
  xlab(
    NULL
  ) +
  scale_y_continuous(
    breaks = seq(0, 275, by = 50),
    limits = c(0, 275),
    expand = c(0, 0)
  ) +
  ylab(
    "Number of publications"
  ) +
  theme_bw() +
  theme(
    panel.grid = element_blank(),
    legend.position = "top",
    aspect.ratio = 1.2/1
  ) +
  guides(fill = guide_legend("Ecosystem: "))


### Figure 1 complete ----

ggarrange(
  fig_1a,
  fig_1b,
  ncol = 2,
  nrow = 1,
  common.legend = FALSE,
  legend = "top",
  labels = "auto")

ggsave("figs/fig1_beta.tiff", width = 18, height = 9, unit = "cm", dpi = 300)



# Figure 4 ----

# PCoA of drivers: which ones affect similar mechanisms?
# First, we do axes.

axes_drivers <- pcoa_drivers$vectors[, c(1, 2)]

axes_drivers <- tibble(
  naming[, 1],
  type[, 1],
  effect[, 1],
  as_tibble(axes_drivers)
) %>%
  rename(
    PC1 = Axis.1,
    PC2 = Axis.2
  )


## Figure 4a ----

plot_drivers <- ggplot(
  data = axes_drivers,
  aes(
    x = PC1,
    y = PC2,
    colour = type,
    shape = effect
  )
) +
  geom_vline(
    xintercept = 0, 
    linetype = "dashed"
  ) + 
  geom_hline(
    yintercept = 0, 
    linetype = "dashed"
  ) + 
  geom_point(
    size = 3
  ) +
  scale_colour_manual(
    name = "Driver types:",
    values = c("litter_quality" = "#D55E00",
               "abiotic" = "#0072B2",
               "biotic" = "#009E73"),
    labels = c("litter_quality" = "Litter quality",
               "abiotic" = "Abiotic",
               "biotic" = "Biotic")
  ) +
  scale_shape_manual(
    name = "Effect:",
    values = c("indirect" = 16,
               "direct" = 17),
    labels = c ("indirect" = "Indirect",
                "direct" = "Direct")
  ) +
  ggtitle(
    NULL
  ) +
  xlab(
    "PCo 1"
  ) +
  ylab(
    "PCo 2"
  ) +
  theme_bw() + 
  theme(
    panel.grid = element_blank(
      
    ),
    legend.position = "top",
    strip.text.x = element_text(
      size = 11, 
      face = "plain", 
      family = "helvetica"
    ),
    axis.title.x = element_text(
      size = 12, 
      face = "plain", 
      vjust = 0, 
      family = "helvetica"
    ),
    axis.title.y = element_text(
      size = 12, 
      face = "plain", 
      vjust = 2, 
      family = "helvetica"
    ),
    legend.title = element_text(
      size = 12, 
      face = "plain", 
      family = "helvetica"
    ),
    legend.text = element_text(
      size = 11, 
      face = "plain", 
      family = "helvetica"
    ),
    axis.text = element_text(
      size = 11, 
      face = "plain", 
      family = "helvetica")
  )


plot_drivers


# To place labels in final plot we used numbers of the biplot (line 111)
# Numbers are drivers' names in the rows in the original tibble

ggsave(
  "figs/fig4a_alpha.tiff",
  width = 17.5,
  height = 15,
  unit = "cm",
  dpi = 300
)



## Figure 4b ----

# Transform drivers back to numeric

numeric_drivers <- drivers %>%
  mutate(
    across(
      everything(), ~ as.numeric(.)
    )
  )

numeric_drivers[numeric_drivers == 1] <- -1

numeric_drivers[numeric_drivers == 2] <- 0

numeric_drivers[numeric_drivers == 3] <- 1


# Get column names for tlater

mechanisms <- colnames(drivers)


# Get loadings and scaling by 1

arrows_drivers <- as_tibble(
  cor(
    numeric_drivers,
    axes_drivers[, 4:5],
    use = "pairwise.complete.obs"
  )
) %>%
  mutate(
    across(
      everything(), ~ . * 1
    )
  )


# Label loadings

arrows_drivers$mechanism <- mechanisms


# Correlation plot

arrows_drivers_plot <- ggplot(
  data = arrows_drivers,
  aes(
    x = 0,
    y = 0,
    xend = PC1,
    yend = PC2
  )
) + 
  geom_vline(
    xintercept = 0, 
    linetype = "dashed"
  ) + 
  geom_hline(
    yintercept = 0, 
    linetype = "dashed"
  ) + 
  ggtitle(
    NULL
  ) +
  xlab(
    "Correlation with PCo 1"
  ) +
  ylab(
    "Correlation with PCo 2"
  ) +
  geom_segment(
    aes(
      group = mechanism
    ),
    linewidth = unit(0.5, "cm"),
    arrow = arrow(
      length = unit(0.25, "cm"),
      type = "open",
      ends = "last"
      
    )
  ) +
  theme_bw() + 
  theme(
    panel.grid = element_blank(
      
    )
  )


arrows_drivers_plot


# Labels correlation plot

arrows_drivers_labels <- arrows_drivers_plot +
  geom_text_repel(
    data = arrows_drivers,
    aes(
      x = PC1,
      y = PC2,
      label = mechanism
    ),
    size = 3
  )


arrows_drivers_labels


# Save plot with names

ggsave(
  "figs/fig4b_alpha.tiff",
  width = 17.5,
  height = 15,
  unit = "cm",
  dpi = 300
)


## Figure 4 complete ----

ggarrange(
  plot_drivers,
  arrows_drivers_plot,
  ncol = 1,
  nrow = 2,
  heights = c(1.15, 1),
  common.legend = FALSE,
  legend = "top",
  labels = "auto"
)


ggsave(
  "figs/fig4_beta.tiff",
  width = 13,
  height = 23,
  unit = "cm",
  dpi = 300
)



# Figure 5 ----

## Figure 5a ----

# PCoA of gaps_drivers: which ones have similar research gaps?
# First, we do axes.

gaps_axes_drivers <- pcoa_gaps$vectors[, c(1, 2)]

gaps_axes_drivers <- tibble(
  gaps[, 1],
  gaps[, 2],
  gaps[, 3],
  as_tibble(gaps_axes_drivers)
) %>%
  rename(
    PC1 = Axis.1,
    PC2 = Axis.2
  )


# Actual panel 5a

plot_gaps <- ggplot(
  data = gaps_axes_drivers,
  aes(
    x = PC1,
    y = PC2,
    colour = type,
    shape = effect
  )
) +
  geom_vline(
    xintercept = 0, 
    linetype = "dashed"
  ) + 
  geom_hline(
    yintercept = 0, 
    linetype = "dashed"
  ) + 
  geom_point(
    size = 3
  ) +
  scale_colour_manual(
    name = "Driver types:",
    values = c("litter_quality" = "#D55E00",
               "abiotic" = "#0072B2",
               "biotic" = "#009E73"),
    labels = c("litter_quality" = "Litter quality",
               "abiotic" = "Abiotic",
               "biotic" = "Biotic")
  ) +
  scale_shape_manual(
    name = "Effect:",
    values = c("indirect" = 16,
               "direct" = 17),
    labels = c ("indirect" = "Indirect",
                "direct" = "Direct")
  ) +
  ggtitle(
    NULL
  ) +
  xlab(
    "PCo 1"
  ) +
  ylab(
    "PCo 2"
  ) +
  theme_bw() + 
  theme(
    panel.grid = element_blank(
      
    ),
    legend.position = "top",
    strip.text.x = element_text(
      size = 11, 
      face = "plain", 
      family = "helvetica"
    ),
    axis.title.x = element_text(
      size = 12, 
      face = "plain", 
      vjust = 0, 
      family = "helvetica"
    ),
    axis.title.y = element_text(
      size = 12, 
      face = "plain", 
      vjust = 2, 
      family = "helvetica"
    ),
    legend.title = element_text(
      size = 12, 
      face = "plain", 
      family = "helvetica"
    ),
    legend.text = element_text(
      size = 11, 
      face = "plain", 
      family = "helvetica"
    ),
    axis.text = element_text(
      size = 11, 
      face = "plain", 
      family = "helvetica")
  )


plot_gaps


# To place labels in final plot we used numbers of the biplot (line 128)
# Numbers are drivers' names in the rows in the original tibble

ggsave(
  "figs/fig5a_alpha.tiff",
  width = 17.5,
  height = 15,
  unit = "cm",
  dpi = 300
)



## Figure 5b ----

# Transform drivers back to numeric

numeric_gaps_drivers <- gaps[c(1:30), c(4:12)] %>%
  mutate(
    across(
      everything(), ~ as.numeric(.)
    )
  )

numeric_gaps_drivers[numeric_gaps_drivers == 1] <- -1

numeric_gaps_drivers[numeric_gaps_drivers == 2] <- 0

numeric_gaps_drivers[numeric_gaps_drivers == 3] <- 1


# Get column names for later

gaps_research <- colnames(gaps[, -c(1:3)])


# Get loadings and scaling by 1

arrows_gaps <- as_tibble(
  cor(
    numeric_gaps_drivers,
    gaps_axes_drivers[, 4:5],
    use = "pairwise.complete.obs"
  )
) %>%
  mutate(
    across(
      everything(), ~ . * 1
    )
  )


# Label loadings

arrows_gaps$mechanism <- gaps_research



# Correlation plot

arrows_gaps_plot <- ggplot(
  data = arrows_gaps,
  aes(
    x = 0,
    y = 0,
    xend = PC1,
    yend = PC2
  )
) + 
  geom_vline(
    xintercept = 0, 
    linetype = "dashed"
  ) + 
  geom_hline(
    yintercept = 0, 
    linetype = "dashed"
  ) + 
  ggtitle(
    NULL
  ) +
  xlab(
    "Correlation with PCo 1"
  ) +
  ylab(
    "Correlation with PCo 2"
  ) +
  geom_segment(
    aes(
      group = mechanism
    ),
    linewidth = unit(0.5, "cm"),
    arrow = arrow(
      length = unit(0.25, "cm"),
      type = "open",
      ends = "last"
      
    )
  ) +
  theme_bw() + 
  theme(
    panel.grid = element_blank(
      
    )
  )


arrows_gaps_plot


# Plot with labels

arrows_gaps_labels <- arrows_gaps_plot +
  geom_text_repel(
    data = arrows_gaps,
    aes(
      x = PC1,
      y = PC2,
      label = mechanism
    ),
    size = 3
  )


arrows_gaps_labels


# Save plot with labels

ggsave(
  "figs/fig5b_alpha.tiff",
  width = 17.5,
  height = 15,
  unit = "cm",
  dpi = 300
)



## Figure 5 complete ----

ggarrange(
  plot_gaps,
  arrows_gaps_plot,
  ncol = 1,
  nrow = 2,
  heights = c(1.15, 1),
  common.legend = FALSE,
  legend = "top",
  labels = "auto"
)


ggsave(
  "figs/fig5_beta.tiff",
  width = 13,
  height = 23,
  unit = "cm",
  dpi = 300
)
