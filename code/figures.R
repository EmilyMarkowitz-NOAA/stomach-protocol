
library(dplyr)
library(ggplot2)
library(tidyr)

### Load stomach data ----------------------------------------------------------

# stomach_data <- c()
# aa <- list.files(path = "G:/EBSdata/EBS2026/Northwest Explorer/Leg 3/STOMACH DATA/", full.names = TRUE)
# aa <- c(aa, list.files(path = "G:/EBSdata/EBS2026/Alaska Knight/Leg 3/CATCH_METIS/stomach/", full.names = TRUE))
# for (i in aa) {
#   stomach_data <- stomach_data |> 
#     dplyr::bind_rows(readr::read_csv(file = i) |> 
#                        dplyr::mutate_all(as.numeric))
# }
# 
# table(stomach_data$SPECIES_CODE)
# nrow(stomach_data)

aa <- list.files(path = here::here("data"), full.names = TRUE, pattern = "Leg")

dat <- data.frame()

for (ii in aa) {
  aaa <- list.files(ii, full.names = TRUE, pattern = ".csv")
  for (iii in aaa) {
    
    if (file.size(iii)>0) {
      dat0 <- read.csv(file = iii, header = TRUE)
      dat0 <- dat0 |> 
        dplyr::select(-REGION, -STRATUM) |> 
        dplyr::mutate(COMMENTS = as.character(COMMENTS), 
                      LENGTH_UNITS = as.character(LENGTH_UNITS),
                      SPAWNING = as.character(SPAWNING),
                      LEG = gsub(pattern = "C:/Users/emily.markowitz/Work/projects/stomach-protocol/data/", replacement = "", x = ii) )
      
      dat <- dat |> 
        dplyr::bind_rows(dat0)
    }
  }
}

dat_stomach <- dat |>   
  dplyr::mutate(length_mm = LENGTH*10, 
                leg_no = substr(x = LEG, start = nchar(LEG), stop = nchar(LEG))) 
names(dat_stomach) <- tolower(names(dat_stomach)) 

# Log into Oracle --------------------------------------------------------------
if (FALSE) {
  if (file.exists("Z:/Projects/ConnectToOracle.R")) {
    # This has a specific username and password because I DONT want people to have access to this!
    source("Z:/Projects/ConnectToOracle.R")
  } else {
    # For those without a ConnectToOracle file
    library(rstudioapi)
    library(RODBC)
    channel <- odbcConnect(dsn = "AFSC", 
                           uid = rstudioapi::showPrompt(title = "Username", 
                                                        message = "Oracle Username", default = ""), 
                           pwd = rstudioapi::askForPassword("Enter Password"),
                           believeNRows = FALSE)
  }
  
  # Pull data from GAP_PRODUCTS --------------------------------------------------
  
  locations <- c(
    "GAP_PRODUCTS.CRUISE",
    "GAP_PRODUCTS.HAUL",
    # "GAP_PRODUCTS.CPUE",
    "GAP_PRODUCTS.SIZECOMP",
    "GAP_PRODUCTS.SPECIMEN",
    "GAP_TAXONOMY.TAXONOMIC_CLASSIFICATION",
    "GAP_PRODUCTS.LENGTH"
  )
  
  print(Sys.Date())
  
  error_loading <- c()
  for (i in 1:length(locations)){
    print(locations[i])
    
    a <- RODBC::sqlQuery(channel, paste0("SELECT * FROM ", locations[i], "; "))
    
    if (is.null(nrow(a))) { # if (sum(grepl(pattern = "SQLExecDirect ", x = a))>1) {
      error_loading <- c(error_loading, locations[i])
    } else {
      write.csv(x = a, 
                here::here("data", "gap_products", 
                           paste0(tolower(gsub(pattern = '.', 
                                               replacement = "_", 
                                               x = locations[i], 
                                               fixed = TRUE)),
                                  ".csv")))
    }
    remove(a)
  }
  error_loading
  
}


aa <- list.files(path = here::here("data", "gap_products"), full.names = TRUE)
dat <- data.frame()

for (ii in aa) {
  dat0 <- read.csv(file = ii, header = TRUE)
  dat0$X <- NULL
  names(dat0) <- tolower(names(dat0))
  nn <- gsub(pattern = ".csv", replacement = "", ii)
  nn <- gsub(pattern = "C:/Users/emily.markowitz/Work/projects/stomach-protocol/data/gap_products/", replacement = "", x = nn)
  assign(x = nn, value = dat0)
}


googledrive::drive_download(file = googledrive::as_id("10Pn3fWkB-Jjcsz4iG7UlR-LXbIVYofy1yHhKkYZhv2M"),
                            type = "csv",
                            overwrite = TRUE, 
                            path = here::here("data", "species-local-names"))

report_spp1 <- read.csv(here::here("data", "species-local-names.csv"), skip = 1) 
  

# Wrangle data -----------------------------------------------------------------

cruise_haul <- dplyr::left_join(gap_products_haul, gap_products_cruise) |> 
  dplyr::filter(year == 2026 & 
                  survey_definition_id == 98) |> 
  dplyr::select(survey_name, survey_definition_id, vessel = vessel_id, cruisejoin, year, hauljoin, haul, vessel_name)  |> 
  dplyr::mutate(leg_no = dplyr::case_when(
    vessel == 134 & haul > 0 & haul <= 54 ~ 1, 
    vessel == 134 & haul >= 55 & haul <= 120 ~ 2, 
    vessel == 134 & haul >=121 & haul <= 200 ~ 3, 
    vessel == 162 & haul > 0 & haul <= 49 ~ 1, 
    vessel == 162 & haul >= 50 & haul <= 115 ~ 2, 
    vessel == 162 & haul >= 116 & haul <= 174 ~ 3, 
    vessel == 162 & haul >= 175 & haul <= 200 ~ 4 
  ), 
  vessel_a = dplyr::case_when(
    vessel ==  134 ~ "NWX", 
    vessel == 162 ~ "AKK"
  )
  ) |> 
  dplyr::mutate(leg = paste0(vessel_a, " Leg ", leg_no))

dat_specimen <- gap_products_specimen |> 
  dplyr::filter(!is.na(species_code) & specimen_sample_type == 1) |> 
  dplyr::select(hauljoin, species_code, length_mm, sex) |> 
  dplyr::mutate(specimen_type = "Age") |> 
  dplyr::left_join(cruise_haul) 

dat_lengths <- gap_products_length |> 
  dplyr::select(hauljoin, species_code, length_mm, sex) |> 
  dplyr::mutate(specimen_type = "Lengths")  |> 
  dplyr::left_join(cruise_haul)

dat <- dat_stomach |> 
  dplyr::select(vessel, haul, species_code, sex, length_mm) |> 
  dplyr::mutate(specimen_type = "Stomach") |> 
  dplyr::left_join(cruise_haul) |> 
  dplyr::bind_rows(dat_lengths |> 
                     dplyr::filter(species_code %in% unique(dat_stomach$species_code))) |> 
  dplyr::bind_rows(dat_specimen |> 
                     dplyr::filter(species_code %in% unique(dat_stomach$species_code))) |> 
  dplyr::filter(year == 2026) |> 
  dplyr::left_join(gap_taxonomy_taxonomic_classification |> 
                     dplyr::filter(active == 1) |> 
                      dplyr::select(species_code, common_name)) |> 
  dplyr::mutate(sex_name = dplyr::case_when(
    sex == 1 ~ "males", 
    sex == 2 ~ "females", 
    sex == 3 ~ "unsexed" ) ) |> 
  dplyr::mutate(specimen_type = factor(x = specimen_type, 
                                       levels = c("Lengths", "Age", "Stomach"), 
                                       labels = c("Lengths", "Age", "Stomach"), 
                                       ordered = TRUE)) |> 
  dplyr::select(survey_definition_id, year, vessel, haul, common_name, leg, leg_no, vessel_name, specimen_type, length_mm, sex, sex_name) #|> 
  # dplyr::filter(!is.na(leg_no) )

### Summary tables -------------------------------------------------------------

dat_summary <- dat |> 
  dplyr::group_by(leg, common_name, specimen_type) |> 
  dplyr::summarise(count = n()) |> 
  dplyr::ungroup() |> 
  dplyr::arrange(leg, common_name, specimen_type)

dat_summary |> 
  tidyr::pivot_wider(names_from = specimen_type, 
                     values_from = count, 
                     id_cols = c(leg, common_name)) |> 
  flextable::flextable() |> 
  flextable::theme_zebra()

dat_summary_total <- dat |> 
  dplyr::group_by(common_name, specimen_type) |> 
  dplyr::summarise(count = n()) |> 
  dplyr::ungroup() |> 
  dplyr::arrange(common_name, specimen_type)

dat_summary_total |> 
  tidyr::pivot_wider(names_from = specimen_type, 
                     values_from = count, 
                     id_cols = c(common_name)) |> 
  flextable::flextable() |> 
  flextable::theme_zebra()

### Figures --------------------------------------------------------------------

figure_print <- ggplot2::ggplot(data = dat |> 
                        dplyr::filter(specimen_type != "Lengths"), 
                      mapping = aes(x = leg_no, 
                               fill = common_name)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Species Count per Leg",
    x = "Leg",
    y = "Count",
    fill = "Common Name"
  ) +
  ggplot2::facet_grid(vars(vessel_name), vars(specimen_type), scales = "free_y") +
  # viridis::scale_fill_viridis(option = "D")
  theme_minimal()

ggsave(filename = here::here("output", "specimen_count_per_leg.png"), 
       width = 6.5, 
       height = 5,
       plot = figure_print)

figure_print <- ggplot2::ggplot(data = dat, # |> 
                      # dplyr::filter(specimen_type != "Lengths"), 
                      mapping = aes(x = common_name, 
                                    group = specimen_type, 
                                    fill = specimen_type)) +
  geom_bar(position = "dodge", na.rm = FALSE) +
  scale_y_continuous() +
  labs(
    title = "Species Counts",
    x = "",
    y = "Count",
    fill = "Specimen Type"
  ) +
  # ggplot2::facet_grid(vars(survey_definition_id)) +
  # viridis::scale_fill_viridis(option = "D")
  theme_minimal() +
  theme(
    legend.position = "inside", 
    legend.position.inside = c(0.3, 0.8),
    axis.text.x = element_text(angle = 90, hjust = 1)
    )

ggsave(filename = here::here("output", "specimen_count.png"), 
       width = 5, 
       height = 5, 
       plot = figure_print)


figure_print <- 
  ggplot2::ggplot(data = dat |> 
                    dplyr::group_by(common_name, specimen_type, length_mm, sex = sex_name) |> 
                    dplyr::summarise(freq = n()) |> 
                    dplyr::ungroup(), # |> 
                    # dplyr::mutate(freq = ifelse(specimen_type == "Lengths", freq/10, freq)) , # |>
                  mapping = aes(x = length_mm,
                                 y = freq,
                                 fill = sex)) +
    ggplot2::geom_bar(position="stack", stat="identity", na.rm = TRUE, alpha = .75) +
    # ggplot2::scale_fill_viridis_d(direction = -1, 
    #                               option = "mako",
    #                               begin = .2,
    #                               end = .6,
    #                               na.value = "transparent", 
    #                               drop = FALSE) +
    ggplot2::scale_y_continuous(name = "", # "Frequency", 
                                expand = c(0, 0), 
                                labels = scales::label_comma(accuracy = 1)) +
    ggplot2::scale_x_continuous(name = "", #stringr::str_to_sentence(paste0(type)), 
                                labels = scales::label_comma(accuracy = 1))  +
    # ggplot2::labs(fill = spp_print) +
    ggplot2::guides(
      fill = guide_legend(title.position = "top",
                          title.hjust = 0.5,
                          title.vjust = -0.5)) +
  theme_bw() +
    ggplot2::theme(
      panel.grid.major.x = element_blank(),
      panel.border = element_rect(fill = NA,
                                  colour = "grey20"),
      legend.text = element_text(size = legend_font_size),
      legend.background = element_rect(colour = "transparent", 
                                       fill = "transparent"),
      legend.key = element_rect(colour = "transparent",
                                fill = "transparent"),
      axis.text = element_blank(),
      axis.ticks = element_blank(),
      legend.position = "bottom",
      legend.box = "horizontal",
      text = element_text(size = 8), 
      legend.box.spacing = unit(0, "pt")) +
    ggplot2::facet_grid(common_name ~ specimen_type, scales = "free", axes = "all")
# }

ggsave(filename = here::here("output", "sizedist_sex.png"), 
       width = 6.5, 
       height = 5, 
       plot = figure_print)

figure_print <- 
  ggplot2::ggplot(data = dat |> 
                    dplyr::group_by(common_name, specimen_type, length_mm) |> 
                    dplyr::summarise(freq = n()) |> 
                    dplyr::ungroup(), # |> 
                    # dplyr::mutate(freq = ifelse(specimen_type == "Lengths", freq/10, freq)) , # |>
                    # dplyr::filter(specimen_type != "Lengths"),
                  mapping = aes(x = length_mm,
                                y = freq,
                                fill = specimen_type)) +
  ggplot2::geom_bar(position="identity", stat="identity", na.rm = TRUE, alpha = .75) +
  # ggplot2::scale_fill_viridis_d(direction = -1, 
  #                               option = "viridis",
  #                               alpha = .75, 
  #                               begin = .2,
  #                               end = .6,
  #                               na.value = "transparent", 
  #                               drop = FALSE) +
  ggplot2::scale_y_continuous(name = "", # "Frequency", 
                              expand = c(0, 0), 
                              labels = scales::label_comma(accuracy = 1)) +
  ggplot2::scale_x_continuous(name = "", #stringr::str_to_sentence(paste0(type)), 
                              labels = scales::label_comma(accuracy = 1))  +
  # ggplot2::labs(fill = spp_print) +
  ggplot2::guides(
    fill = guide_legend(title = "", 
                        title.position = "top",
                        title.hjust = 0.5,
                        title.vjust = -0.5)) +
  theme_bw() +
  ggplot2::theme(
    panel.grid.major.x = element_blank(),
    panel.border = element_rect(fill = NA,
                                colour = "grey20"),
    legend.text = element_text(size = legend_font_size),
    legend.background = element_rect(colour = "transparent", 
                                     fill = "transparent"),
    legend.key = element_rect(colour = "transparent",
                              fill = "transparent"),
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    legend.position = "bottom",
    # legend.position = "inside", 
    # legend.position.inside = c(0.8, 0.8),
    legend.box = "horizontal",
    text = element_text(size = 8), 
    legend.box.spacing = unit(0, "pt")) +
  ggplot2::facet_wrap(vars(common_name), scales = "free", )
# }

ggsave(filename = here::here("output", "sizedist.png"), 
       plot = figure_print, 
       width = 4, 
       height = 5)




