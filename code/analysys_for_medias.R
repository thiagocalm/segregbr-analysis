# 0. Setup ----------------------------------------------------------------

# Options
options(scipen = 999) # Disable scientific notation for numbers

# libraries
library(here) # For file path management
library(fs) # For file system operations
library(censobr) # For accessing Brazilian census data
library(tidyverse) # For data manipulation and visualization
library(tidylog) # For logging tidyverse operations
library(geobr) # For accessing Brazilian geographic data
library(arrow) # For reading and writing data in Parquet format
library(sfarrow) # For reading and writing spatial data in Parquet format
library(sf) # For working with sf objects
library(ggrepel) # for adding labels to the map
library(glue)
library(forcats)

# 1. Inputs ---------------------------------------------------------------

## Parameters
lista_estados <- c("AC", "AL", "AP", "AM", "BA", "CE", "DF", "ES", "GO",
                   "MA", "MT", "MS", "MG", "PA", "PB", "PR", "PE", "PI",
                   "RJ", "RN", "RS", "RO", "RR", "SC", "SP", "SE", "TO")

# Get data to be evaluated

segreg <- sfarrow::st_read_parquet(
  here::here("data","sf_segregation_indices_all_years.parquet")
)

# municipalities

segreg_munic <- segreg |>
  filter(unit_type == "muni")

# metropolitan regions

segreg_metro <- segreg |>
  filter(unit_type == "metro")

# auxiliar table for name of states and regions by metropolitan areas and municipalities

aux_metro <- segreg_metro |>
  st_drop_geometry() |>
  filter(year == 2022, code_tract != "Total") |>
  select(name_region, name_state, name_metro) |> distinct()

aux_metro_complete <- segreg_metro |>
  st_drop_geometry() |>
  filter(code_tract != "Total") |>
  select(name_region, name_state, name_metro) |> distinct()

aux_munic <- segreg_munic |>
  st_drop_geometry() |>
  filter(year == 2022, code_tract != "Total") |>
  select(name_region, name_state, name_muni,name_metro, code_muni, n_total) |> distinct()

# data with auxiliar indicators from assessment

aux_evaluation <- read_parquet(
  here::here("inputs","avaliacao_dados","indicadores_por_muni.parquet")
)


# G1 - Neighborhoods with higher segregation ------------------------------

# Compute ranking for municipalities

t1 <- segreg_munic |>
  st_drop_geometry() |>
  filter(code_tract == "Total", year == 2022) |>
  select(name_region, name_state, code_muni, name_muni, dissimilarity)

# excluding municipalities

munic_keep <- aux_evaluation |>
  filter(year == 2022) |>
  reframe(
    avg = mean(heterogeneity_index, na.rm = T),
    sd = sd(heterogeneity_index, na.rm = T),
    cv = sd / avg,
    .by = c(code_muni)
  )

munic_keep <- munic_keep |>
  filter(sd != 0) |>
  filter(avg >= 3) |>
  filter(cv <= 0.3)

t1 <- t1 |>
  filter(code_muni %in% munic_keep$code_muni) |>
  # adding race distribution
  left_join(
    segreg_munic |>
      st_drop_geometry() |>
      filter(code_tract == "Total", year == 2022) |>
      filter(code_muni %in% t1$code_muni) |>
      select(code_muni, percent_preta_ou_parda, n_total),
    by = join_by(code_muni)
  ) |>
  # drop munic with less than 10% of Negros
  filter(percent_preta_ou_parda >= .1) |>
  arrange(desc(dissimilarity))

# creating auxiliar for capitals

aux_capital <- aux_munic |>
  reframe(
    n_total = sum(n_total),
    .by = c(name_state, code_muni)
  ) |>
  arrange(name_state, desc(n_total)) |>
  mutate(order = row_number(),
         .by = c(name_state)) |>
  filter(order == 1) |>
  select(-order, -n_total, -name_state)

# choosing capitals

capitals <- t1 |>
  right_join(
    aux_capital,
    by = join_by(code_muni)
  )

# filter tracts from chosen municipalities

t2 <- segreg_munic |>
  st_drop_geometry() |>
  filter(year == 2022, code_tract != "Total", unit_type == "muni") |>
  select(code_tract, code_muni, name_muni, name_state, name_region,name_neighborhood, dissimilarity) |>
  right_join(
    capitals |> select("dissimilarity_muni" = dissimilarity, code_muni),
    by = join_by(code_muni)
    ) |>
  filter(!is.na(name_neighborhood)) |>
  arrange(code_muni, desc(dissimilarity)) |>
  mutate(
    order = row_number(),
    .by = c(code_muni)
  ) |>
  filter(order == 1) |>
  select(-order) |>
  arrange(desc(dissimilarity_muni))

rm(capitals,aux_capital)

t2 |>
  select(name_region, name_state, name_muni, name_neighborhood, dissimilarity_muni)

clipr::write_last_clip()
