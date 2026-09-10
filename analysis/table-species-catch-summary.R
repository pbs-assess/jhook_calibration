d <- readRDS("data-raw/jhook_sampsall_clean.rds")

glimpse(d)


d <- d |> dplyr::select(time_deployed, year, hook_desc, species_common_name, catch_count)

count <- d |>
  filter(catch_count >0) |>
  mutate(catch_count = as.numeric(catch_count))

count[is.na(count)]  <- " "

count <- count  |>
  #filter(sex == 2) |>
  pivot_wider(
    names_from = species_common_name,
    values_from = (catch_count)
  )

count <- data.frame(count)
count[is.na(count)]  <- " "

colnames(count)

count |>
  #dplyr::select(tim, hook_desc, mean_1,min_1 ,max_1, mean_2 ,min_2 ,max_2,  mean,   min,   max)  |>
  arrange(time_deployed, hook_desc ) |>
  knitr::kable(
    # format = "simple",
    #"html",
    format = "latex",
    col.names = c(
      "Time set deployed", "Year", "Hook type", "Big Skate", "Copper Rockfish", "Fish eating star", "inanimate object", "Lingcod", "Longnose Skate", "Pacific Spiny Dogfish",  "Pacific Cod" ,"Pacific Halibut" ,"Pacific Sanddab",  "Petrale Sole", "Plainfin Midshipman",  "Quillback Rockfish",  "Sea Mouse",  "Sponges", "Spotted Ratfish",  "Sunflower Starfish", "Yelloweye Rockfish"),
    booktabs = TRUE,
    #align = "llllll",
    align = "c",
    caption = "Total catch in pieces by set and hook type of all species encountered in the J-hook and circle hook comparative set in 2023 and 2024.",
    label = "model-configs"
  ) |>
  #kableExtra::column_spec(1, width = "6.5cm") |>
  #kableExtra::add_header_above(c(" " = 1, "Start" = c(5,6), "End" = c(7,8)))  |>
  #kableExtra::column_spec(2:7, width = "4cm") |>
  #kableExtra::column_spec(1:14, width = "4cm") |>
  kableExtra::row_spec(0, bold = TRUE)  |>  # header styling
  kableExtra::kable_styling(full_width = FALSE)

