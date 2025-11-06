
library(tidyverse)
library(here)
library(sf)
library(camiller)
library(janitor)
library(glue)
library(stylehaven)
library(rlang)

# Get data dictionary 
nri_metadata <- read_csv(here("input_data/NRI_Shapefile_CensusTracts/NRIDataDictionary.csv"))

# Read NRI shapefile for USA 
nri_tbl <- read_sf(here("input_data/NRI_Shapefile_CensusTracts")) %>% 
  clean_names %>% 
  as_tibble

# Filter to CT 
nri_ct_tbl <- nri_tbl %>% 
  filter(state == 'Connecticut')

# There are 57 tracts with relatively moderate or higher risk ratings 
nri_ct_tbl %>% 
  count(risk_ratng)

inp_state <- "Connecticut"

# Get CT shapefile
nri_ct_shp <- read_sf(here("input_data/NRI_Shapefile_CensusTracts")) %>% 
  clean_names %>% 
  filter(state == inp_state)

# Risk rating map 
rr_map <- nri_ct_shp %>% 
  select(tract, risk_ratng) %>% 
  mutate(risk_ratng = case_when(risk_ratng %in% c("Relatively Low", "Very Low") ~ "Relatively or Very Low",
                                TRUE ~ risk_ratng)) %>%
  ggplot() + 
  geom_sf(aes(geometry=geometry, fill=risk_ratng), linewidth = .15) + 
  scale_fill_manual(values = c("Relatively High" = "#0000FF", 
                               "Relatively Moderate" = "#BCBCFF", 
                               "Relatively or Very Low" = "#FF0000"),
                    na.value = "#e9e9e9") +
  theme_din() +
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(
          margin = margin(b = 4),
          size = 28
        ),
        plot.subtitle = element_text(
          margin = margin(b = 20),
          size = 21
        ),
        strip.text = element_text(size = 18),
        legend.title = element_text(size = 17),
        legend.text = element_text(size = 16),
        plot.caption = element_text(size = 16)
  ) + 
  labs(fill = "Risk Rating", title = glue("Risk rating among {inp_state} tracts"), subtitle = "FEMA National Risk Index")  
 
# Write risk rating plot to output 
write_plot(rr_map,
           filename = glue("{str_replace_all(tolower(inp_state), ' ', '_')}_rr"),  # Use the list's name as the filename
           dir = "plots/risk_ratings",
           dpi = 220, 
           add_logo = FALSE,
           devs = list(png = "png"),
           separate_dirs = FALSE,
           width = 7,
           height = 4.5
)
  
  
# Get names of relevant risks  
risk_vars <- nri_ct_tbl %>% 
  select(ends_with("riskr")) %>% 
  colnames
relevant_risk_vars <- risk_vars[map_vec(risk_vars, ~nri_ct_tbl %>% select(tract, !!sym(.x)) %>%
                                          count(!!sym(.x)) %>% filter(!!sym(.x) %in% c("Very High", "Relatively High", "Relatively Moderate")) %>%
                                          nrow) > 0]
# Risk rating maps by hazard type 
walk(relevant_risk_vars, function(inp_risk_var){
  
  # Get risk label
  risk_lab <- nri_metadata %>% 
    clean_names %>% 
    mutate(field_name = str_replace_all(tolower(field_name), ' ',  '_')) %>% 
    filter(field_name == inp_risk_var) %>% 
    pull(relevant_layer)
  
  rr_map <- nri_ct_shp %>% 
    select(tract, !!sym(inp_risk_var)) %>% 
    mutate(!!sym(inp_risk_var) := case_when(!!sym(inp_risk_var) %in% c("Relatively Low", "Very Low") ~ "Relatively or Very Low",
                                  TRUE ~ !!sym(inp_risk_var))) %>%
    ggplot() + 
    geom_sf(aes(geometry=geometry, fill=!!sym(inp_risk_var)), linewidth = .15) + 
    scale_fill_manual(values = c("Relatively High" = "#0000FF", 
                                 "Relatively Moderate" = "#BCBCFF", 
                                 "Relatively or Very Low" = "#FF0000"),
                      na.value = "#e9e9e9") +
    theme_din() +
    theme(panel.grid.major = element_blank(), 
          panel.grid.minor = element_blank(),
          axis.text = element_blank(),
          plot.title = element_text(
            margin = margin(b = 4),
            size = 28
          ),
          plot.subtitle = element_text(
            margin = margin(b = 20),
            size = 21
          ),
          strip.text = element_text(size = 18),
          legend.title = element_text(size = 17),
          legend.text = element_text(size = 16),
          plot.caption = element_text(size = 16)
    ) + 
    labs(fill = risk_lab, title = glue("{risk_lab} risk rating among {inp_state} tracts"), subtitle = "FEMA National Risk Index")  
  
  # Write risk rating plot to output 
  write_plot(rr_map,
             filename = glue("{str_replace_all(tolower(inp_state), ' ', '_')}_{str_replace_all(tolower(risk_lab), ' ', '_')}_rr"),  # Use the list's name as the filename
             dir = "plots/risk_ratings",
             dpi = 220, 
             add_logo = FALSE,
             devs = list(png = "png"),
             separate_dirs = FALSE,
             width = 7,
             height = 4.5
  )
  
})

## Annualized Frequency by hazard type

# Get annualized freq vars 
annualized_freq_vars <- str_replace(relevant_risk_vars, "_riskr", "_afreq")

# Risk rating maps by hazard type 
walk(annualized_freq_vars, function(inp_var){
  
  # Get risk label
  inp_lab <- nri_metadata %>% 
    clean_names %>% 
    mutate(field_name = str_replace_all(tolower(field_name), ' ',  '_')) %>% 
    filter(field_name == inp_var) %>% 
    pull(relevant_layer)
  
  tmp_map <- nri_ct_shp %>% 
    select(tract, !!sym(inp_var)) %>% 
    mutate(!!sym(inp_var) := case_when(!!sym(inp_var) == -9999 ~ NA, 
                                       TRUE ~ !!sym(inp_var))) %>%
    ggplot() + 
    geom_sf(aes(geometry=geometry, fill=!!sym(inp_var)), linewidth = .15) + 
    rcartocolor::scale_fill_carto_c(palette = "PurpOr", 
                                    na.value = "#e9e9e9") +
    theme_din() +
    theme(panel.grid.major = element_blank(), 
          panel.grid.minor = element_blank(),
          axis.text = element_blank(),
          plot.title = element_text(
            margin = margin(b = 4),
            size = 28
          ),
          plot.subtitle = element_text(
            margin = margin(b = 20),
            size = 21
          ),
          strip.text = element_text(size = 18),
          legend.title = element_text(size = 17),
          legend.text = element_text(size = 16),
          plot.caption = element_text(size = 16)
    ) + 
    labs(fill = inp_lab, title = glue("{inp_lab} annualized frequency among {inp_state} tracts"), subtitle = "FEMA National Risk Index")  
  
  # Write risk rating plot to output 
  write_plot(tmp_map,
             filename = glue("{str_replace_all(tolower(inp_state), ' ', '_')}_{str_replace_all(tolower(inp_lab), ' ', '_')}"),  # Use the list's name as the filename
             dir = "plots/annualized_freq",
             dpi = 220, 
             add_logo = FALSE,
             devs = list(png = "png"),
             separate_dirs = FALSE,
             width = 7,
             height = 4.5
  )
  
})


#######


## Plots of hazards by risk scores 

# Risk rating map 
rs_map <- nri_ct_shp %>% 
  select(tract, risk_score) %>% 
  ggplot() + 
  geom_sf(aes(geometry=geometry, fill=risk_score), linewidth = .15) + 
  rcartocolor::scale_fill_carto_c(palette = "PurpOr", 
                                  na.value = "#e9e9e9") +
  theme_din() +
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(),
        axis.text = element_blank(),
        plot.title = element_text(
          margin = margin(b = 4),
          size = 28
        ),
        plot.subtitle = element_text(
          margin = margin(b = 20),
          size = 21
        ),
        strip.text = element_text(size = 18),
        legend.title = element_text(size = 17),
        legend.text = element_text(size = 16),
        plot.caption = element_text(size = 16)
  ) + 
  labs(fill = "Risk Score", title = glue("Risk score among {inp_state} tracts"), subtitle = "FEMA National Risk Index")  

# Write risk rating plot to output 
write_plot(rs_map,
           filename = glue("{str_replace_all(tolower(inp_state), ' ', '_')}_rs"),  # Use the list's name as the filename
           dir = "plots/risk_scores",
           dpi = 220, 
           add_logo = FALSE,
           devs = list(png = "png"),
           separate_dirs = FALSE,
           width = 7,
           height = 4.5
)



# Risk score maps by hazard type 
relevant_risk_score_vars <- str_replace_all(relevant_risk_vars, "riskr", "risks") 

walk(relevant_risk_score_vars, function(inp_risk_var){
  
  # Get risk label
  risk_lab <- nri_metadata %>% 
    clean_names %>% 
    mutate(field_name = str_replace_all(tolower(field_name), ' ',  '_')) %>% 
    filter(field_name == inp_risk_var) %>% 
    pull(relevant_layer)
  
  rs_map <- nri_ct_shp %>% 
    select(tract, !!sym(inp_risk_var)) %>% 
    ggplot() + 
    geom_sf(aes(geometry=geometry, fill=!!sym(inp_risk_var)), linewidth = .15) + 
    rcartocolor::scale_fill_carto_c(palette = "PurpOr", 
                                    na.value = "#e9e9e9") +
    theme_din() +
    theme(panel.grid.major = element_blank(), 
          panel.grid.minor = element_blank(),
          axis.text = element_blank(),
          plot.title = element_text(
            margin = margin(b = 4),
            size = 28
          ),
          plot.subtitle = element_text(
            margin = margin(b = 20),
            size = 21
          ),
          strip.text = element_text(size = 18),
          legend.title = element_text(size = 17),
          legend.text = element_text(size = 16),
          plot.caption = element_text(size = 16)
    ) + 
    labs(fill = risk_lab, title = glue("{risk_lab} risk score among {inp_state} tracts"), subtitle = "FEMA National Risk Index")  
  
  # Write risk rating plot to output 
  write_plot(rs_map,
             filename = glue("{str_replace_all(tolower(inp_state), ' ', '_')}_{str_replace_all(tolower(risk_lab), ' ', '_')}_rs"),  # Use the list's name as the filename
             dir = "plots/risk_scores",
             dpi = 220, 
             add_logo = FALSE,
             devs = list(png = "png"),
             separate_dirs = FALSE,
             width = 7,
             height = 4.5
  )
  
})
