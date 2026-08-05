##Creating CARLA color theme## 
##K.Mercer 08/05/26##

library(ggplot2)

# CARLA Brand Colors
carla_colors <- list(
  dark_teal  = "#314C5D",  # primary logo color
  light_teal = "#8FADB3",
  med_teal   = "#618A91",
  muted_red  = "#916861",
  black      = "#000000",
  white      = "#FEFEFE"
)

# Main CARLA theme
theme_carla <- function(base_size = 12,
                        base_family = "Open Sans") {
  
  theme_minimal(base_size = base_size,
                base_family = base_family) %+replace%
    
    theme(
      # Backgrounds
      plot.background = element_rect(
        fill = carla_colors$white,
        color = NA
      ),
      
      panel.background = element_rect(
        fill = carla_colors$white,
        color = NA
      ),
      
      # Titles (use Quiche if installed)
      plot.title = element_text(
        family = "Quiche",
        face = "bold",
        size = rel(1.8),
        color = carla_colors$dark_teal,
        margin = margin(b = 8)
      ),
      
      plot.subtitle = element_text(
        family = base_family,
        color = carla_colors$med_teal,
        size = rel(1.05),
        margin = margin(b = 12)
      ),
      
      plot.caption = element_text(
        family = base_family,
        color = carla_colors$dark_teal,
        size = rel(0.85)
      ),
      
      # Axes
      axis.title = element_text(
        family = base_family,
        face = "bold",
        color = carla_colors$dark_teal
      ),
      
      axis.text = element_text(
        family = base_family,
        color = carla_colors$black
      ),
      
      axis.line = element_line(
        color = carla_colors$dark_teal,
        linewidth = 0.4
      ),
      
      # Gridlines
      panel.grid.major = element_line(
        color = carla_colors$light_teal,
        linewidth = 0.4
      ),
      
      panel.grid.minor = element_blank(),
      
      # Legend
      legend.position = "bottom",
      
      legend.title = element_text(
        family = base_family,
        face = "bold",
        color = carla_colors$dark_teal
      ),
      
      legend.text = element_text(
        family = base_family,
        color = carla_colors$black
      ),
      
      # Facets
      strip.background = element_rect(
        fill = carla_colors$dark_teal,
        color = NA
      ),
      
      strip.text = element_text(
        family = base_family,
        face = "bold",
        color = carla_colors$white
      )
    )
}

# Discrete color palette
scale_color_carla <- function(...) {
  scale_color_manual(
    values = c(
      carla_colors$dark_teal,
      carla_colors$med_teal,
      carla_colors$light_teal,
      carla_colors$muted_red
    ),
    ...
  )
}

scale_fill_carla <- function(...) {
  scale_fill_manual(
    values = c(
      carla_colors$dark_teal,
      carla_colors$med_teal,
      carla_colors$light_teal,
      carla_colors$muted_red
    ),
    ...
  )
}

# Optional palette object for other uses
carla_palette <- c(
  "Dark Teal"  = "#314C5D",
  "Medium Teal" = "#618A91",
  "Light Teal" = "#8FADB3",
  "Muted Red"  = "#916861"
)

##test in R ## 
ggplot(mtcars,
       aes(wt, mpg, color = factor(cyl))) +
  geom_point(size = 3) +
  scale_color_carla() +
  labs(
    title = "Vehicle Fuel Efficiency",
    subtitle = "CARLA-branded visualization",
    x = "Weight",
    y = "Miles per Gallon",
    color = "Cylinders"
  ) +
  theme_carla()
