## Data Visualization (GOVT16-QSS17) Fall 2026
## Project 2: State Supreme Court Judges Ideology 
##
## Name: Ellie Zimmerman
## Date: November 13th, 2026

## Loading Packages and Dataset ----
library(tidyverse)
library(sf)
library(sp)
library(tigris)
library(dplyr)
library(lwgeom)
library(haven)
library(ggtext)
library(cowplot)

judges <- read.csv("/Users/elliezimmerman/Desktop/26FQSS17/Project 2/Data/ideology_data.csv")
# judges <- read.csv(file.choose())
names(judges)
glimpse(judges)

voting <- read_dta("/Users/elliezimmerman/Desktop/26FQSS17/Project 2/Data/voting_dataset.dta")
# voting <- read.csv(file.choose())
names(voting)
glimpse(voting)

## Cleaning Data ----
judges <- judges %>%
  mutate(party = factor(democrat, 
                  levels = c(1, 0),
                  labels = c("Democrat", "Other")))
glimpse(judges)

voting <- voting %>%
  mutate(statename = state.name[as.integer(state)]) 
voting$statename

voting <- voting %>%
  mutate(party = factor(democrat, 
                  levels = c(1, 0),
                  labels = c("Democrat", "Other")))

states_sf <- states(cb = TRUE, resolution = "20m", year = 2019) %>%
  filter(!STUSPS %in% c("PR", "VI", "GU", "AS", "MP")) %>%  
  shift_geometry()   #moves Alaska and Hawaii
glimpse(states_sf)

## Plotting ---
## Building theme for plots ----

judicial_theme <- function(base_size = 10, base_family = "Georgia") {
  theme_minimal(base_size = base_size, base_family = base_family)+ 
  theme(
    plot.background   = element_rect(fill = NA, color = NA),
    panel.background  = element_rect(fill = NA, color = NA),
    legend.background = element_rect(fill = NA, color = NA),
    panel.grid.minor  = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0, size = 12),
    plot.title.position = "plot"
)
}
judicial_theme()


judicial_theme_map <- function(base_size = 10, base_family = "Georgia") {
  theme_void(base_size = base_size, base_family = base_family)+ 
  theme(
    plot.background   = element_rect(fill = NA, color = NA),
    panel.background  = element_rect(fill = NA, color = NA),
    legend.background = element_rect(fill = NA, color = NA),
    panel.grid.minor  = element_blank(),
    plot.title = element_text(face = "bold", hjust = 0, size = 12),
    plot.title.position = "plot"
)
}
judicial_theme_map()

## USA MAP ----

gap.2014 <- judges %>%
     filter(year == 2014) %>%
     group_by(statename, year) %>%
     summarize(court = mean(pajid, na.rm = TRUE), .groups = "drop") %>%
     left_join(voting %>% distinct(statename, year, citizen_ideo),
               by = c("statename", "year")) %>%
     group_by(statename) %>%
     summarize(gap = mean(court - citizen_ideo, na.rm = TRUE), .groups = "drop")
gap.2014

gap_sf <- states_sf %>%
  left_join(gap.2014, by = c("NAME" = "statename"))

pal <- c("#B2182B", "#E8806E", "#F7F7F7", "#7FA6D6", "#2166AC")

ideo.gap.map <- ggplot(gap_sf) +
  geom_sf(aes(fill = gap), color = "black", linewidth = 0.15) +
  geom_sf(data = filter(gap_sf, NAME %in% c("Texas", "Washington")),
          fill = NA, color = "black", linewidth = 1) +
scale_fill_gradientn(
  colors = pal, limits = c(-40, 40), oob = scales::squish,
  breaks = c(-40, -20, 0, 20, 40),
  labels = c("\u2264-40\nCourt more\nconservative", "-20",
             "0\nMatches\nresidents", "+20",
             "\u2265+40\nCourt more\nliberal"),
  name = "Court ideology (PAJID) minus citizen ideology",
  na.value = "grey80") +
guides(fill = guide_colorbar(title.position = "top", title.hjust = 0.5,
                             barwidth = 15, barheight = 0.5)) +
judicial_theme_map()+
  theme(legend.position = "bottom",
      legend.text = element_text(size = 8, lineheight = 1.05))
ideo.gap.map

## State Story ----
state_panel <- function(state_name, caption = NULL, court_col = "#264653", public_col = "#E69F00") {

  df <- judges %>%
    filter(statename == state_name) %>%
    group_by(year) %>%
    summarize(court_mean = mean(pajid, na.rm = TRUE), .groups = "drop") %>%
    left_join(voting %>% filter(statename == state_name) %>%
                distinct(year, citizen_ideo), by = "year") %>%
    pivot_longer(c(court_mean, citizen_ideo),
                 names_to = "group", values_to = "score") %>%
    mutate(group = recode(group,
                          court_mean = "Court",
                          citizen_ideo = "Public"))

  grad <- adjustcolor(colorRampPalette(
    c("#B2182B", "#E8806E", "#F7F7F7", "#7FA6D6", "#2166AC"))(200), alpha.f = 0.4)

  ggplot(df, aes(year, score, color = group)) +
    annotation_raster(matrix(rev(grad), ncol = 1),
                      xmin = -Inf, xmax = Inf, ymin = 0, ymax = 100,
                      interpolate = TRUE) +
    geom_line(linewidth = 1.1, na.rm = TRUE) +
    annotate("text", x = 2012, y = 95, label = "More liberal",
           hjust = 1, vjust = 1, size = 3, fontface = "italic",
           family = "Georgia", color = "#2166AC") +
    annotate("text", x = 2012, y = 5, label = "More conservative",
           hjust = 1, vjust = 0, size = 3, fontface = "italic", color = "#B2182B")+
    coord_cartesian(xlim = c(1970, 2014), ylim = c(0, 100), expand = FALSE) +
    scale_color_manual(values = c("Court" = court_col, "Public" = public_col)) +
 labs(title = state_name,
      subtitle = paste0("<span style='color:", court_col, ";'>Court</span> vs. ",
                       "<span style='color:", public_col, ";'>Citizen</span> ideology"),
     caption = stringr::str_wrap(caption, 62),
     x = NULL, y = "Ideology") +
judicial_theme() +
theme(
  legend.position = "none",
  plot.title = element_text(face = "bold", size = 10, hjust = 0,
                            margin = margin(b = 2)),
  plot.subtitle = element_markdown(size = 10, hjust = 0, family = "Georgia",
                                   margin = margin(b = 8)),
  plot.margin = margin(14, 12, 6, 12),
  plot.caption = element_text(hjust = 0, size = 8.5, color = "grey30",
                                lineheight = 1.1, margin = margin(t = 6)),
    plot.caption.position = "plot"
)
}

#Texas Court is more conservative than public
texas.story <- state_panel("Texas")
texas.story <- texas.story +
  annotate("point", x = 1995, y = 32, size = 2, stroke = 1.1, fill = NA) +
  annotate("text",  x = 1995, y = 60, label = "Court flips more conservative than citizens in 1995", family = "Georgia",
            size = 2.5)
texas.story

#Washington Court is more liberal than the public
washington.story <- state_panel("Washington")
washington.story <- washington.story +
  annotate("point", x = 1994, y = 50, size = 2, stroke = 1.1, fill = NA) +
  annotate("text",  x = 1998, y = 25, label = "Court flips more liberal than citizens in 1994", family = "Georgia",
            size = 2.5)
washington.story


## Putting it together ----

sum(abs(gap.2014$gap) > 10) #in 26 states the gap between court and citizen ideology sits more than 10 points apart

bg  <- "#F4EFE6"
pad <- theme(plot.margin = margin(8, 12, 8, 12))

note_text <- paste0(
  "PAJID (party-adjusted judge ideology) estimates each justice's ideology from their party, how they were selected and the ideology of whoever\n",
  "selected them (governor, legislature, or voters). It runs from 0 (most conservative) to 100 (most liberal), the same\ scale as citizen ideology.\n", 
  "Court scores are averages across justices.")

full_bg <- ggdraw() +
  theme(plot.background = element_rect(fill = bg, color = NA)) +
  draw_label("State Supreme Court Ideology Often Diverges from State Citizens",
             fontface = "bold", fontfamily = "Georgia", size = 18,
             x = 0.02, y = 0.975, hjust = 0, vjust = 1) +
  draw_label(paste0("In 2014, 26 of 50 state supreme courts sat more than 10 points from state citzens"),
           fontfamily = "Georgia", size = 10, color = "grey25",
           x = 0.02, y = 0.935, hjust = 0, vjust = 1) +
  draw_plot(ideo.gap.map + pad,         x = 0,   y = 0.17, width = 0.62,  height = 0.75) +
draw_plot(washington.story + pad, x = 0.6, y = 0.55, width = 0.37, height = 0.36) +
draw_plot(texas.story + pad,      x = 0.6, y = 0.17, width = 0.37, height = 0.36) +
draw_label(note_text, fontfamily = "Georgia", size = 8, color = "grey35",
           x = 0.02, y = 0.1, hjust = 0, vjust = 1, lineheight = 1.1) +
draw_label("Source: State supreme court PAJID scores and citizen ideology scores from Hughes, Wilhelm and Wang (2023)",
           fontfamily = "Georgia", size = 8, color = "grey40",
           x = 0.02, y = 0.02, hjust = 0)
full_bg


connectors <- data.frame(
  state = c("Washington", "Texas"),
  x    = c(0.18, 0.329),    
  y    = c(0.82, 0.47),
  xend = c(0.604, 0.604),   
  yend = c(0.715, 0.27)     
)

full_linked <- full_bg +
  geom_curve(data = filter(connectors, state == "Washington"),
             aes(x = x, y = y, xend = xend, yend = yend),
             curvature = -0.3, color = "black", linewidth = 0.4,
             linetype = "dashed", inherit.aes = FALSE) +
  geom_curve(data = filter(connectors, state == "Texas"),
             aes(x = x, y = y, xend = xend, yend = yend),
             curvature = -0.2, color = "black", linewidth = 0.4,
             linetype = "dashed", inherit.aes = FALSE)
full_linked

ggsave("court_ideology.png", full_linked, width = 13, height = 7.5,
       dpi = 300, bg = bg)


## cairo_pdf("court_ideology.pdf", width = 13, height = 7.5, bg = bg)
