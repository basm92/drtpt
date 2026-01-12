library(tidyverse); library(patchwork); library(tidyjson); library(ggthemes)
all_together <- read_csv2('./data/candidate_data/parliament_churn.csv')
# Compute the retention rates
parliaments <- all_together$url |> unique()

compute_retentions <- function(number, dataset, order=1){
  # Dataset being "all_together"
  names_first_parliament <- dataset |>
    filter(url == parliaments[number]) |>
    select(naam) |>
    pull()
  
  year <- as.numeric(str_extract(parliaments[number], "\\d{4}"))
  if(year <= 1887){
    # You need two parliaments ahead because half of parliament replaced each 2 yrs
    names_next <- dataset |>
      filter(url == parliaments[number+order*2]) |>
      select(naam) |>
      pull() |>
      unique()
    } else{
  # You need one parliament ahead because regular elections for whole parl each 4yrs
  names_next <- dataset |>
    filter(url == parliaments[number+order*1]) |>
    select(naam) |>
    pull() |> 
    unique()
  }
  # Compute the parliamentary churn/retention rate on the basis of common names
  retention_rate <- sum(is.element(names_next, names_first_parliament))/min(length(names_first_parliament),100)
  if(year >= 1959){
    retention_rate <- sum(is.element(names_next, names_first_parliament))/min(length(names_first_parliament),150)
  }
  out <- tibble(parliament = parliaments[number], rr = retention_rate)
  return(out)
}

# Compute first and second order retentions
retentions1 <- map(1:(length(parliaments)-1), ~ compute_retentions(.x, all_together, 1)) |>
  list_rbind()
retentions2 <- map(1:(length(parliaments)-1), ~ compute_retentions(.x, all_together, 2)) |>
  list_rbind()
retentions <- left_join(retentions1, retentions2, by='parliament')

# Compute average per parliament
app <- all_together |> 
  group_by(url) |> 
  summarize(hmt = mean(howmanytimes))

# Now, calculate retentions and app for France:
everything_final <- read_csv2("./data/candidate_data/parliament_churn_france.csv")
legislatures <- everything_final$assembly_name |> unique()
compute_retentions_france <- function(number, dataset, order=1){
  names_first_parliament <- dataset |>
    filter(assembly_name == legislatures[number]) |>
    select(Nom) |>
    pull()
  
  names_next <- dataset |>
    filter(assembly_name == legislatures[number+order*1]) |>
    select(Nom) |>
    pull() |> 
    unique()
  
  retention_rate <- sum(is.element(names_next, names_first_parliament))/length(names_first_parliament)
  out <- tibble(parliament = legislatures[number], rr = retention_rate)
  return(out)
}

retentions1 <- map(1:(length(legislatures)-1), ~ compute_retentions_france(.x, everything_final, 1)) |>
  list_rbind()
retentions2 <- map(1:(length(legislatures)-1), ~ compute_retentions_france(.x, everything_final, 2)) |>
  list_rbind()
retentions_france <- left_join(retentions1, retentions2, by='parliament')
app_france <- everything_final |>
  group_by(assembly_name) |> 
  summarize(hmt = mean(howmanytimes)) |>
  arrange(str_extract(assembly_name, "\\d{4}"))

# American data
# Download from  https://bioguide.congress.gov/search
congress_data <- list.files("./data/candidate_data/congress/") |> map(~ jsonlite::read_json(paste0('./data/candidate_data/congress/', .x, collapse='')))
meta_stuff <- congress_data |> 
  spread_all(recursive = TRUE) 

congress_data <- congress_data |>
  enter_object(jobPositions) |>
  gather_array() |>
  spread_all()

#meta_stuff |> tidyjson::json_get_column(jstring(c('jobPositions', 'congressAffiliation')))
# Fix this
congress_dates <- congress_data |>
  select(congressAffiliation.congress.congressNumber, congressAffiliation.congress.startDate) |>
  as_tibble() |>
  distinct() |>
  group_by(congressAffiliation.congress.congressNumber) |>
  slice_min(congressAffiliation.congress.startDate)

cleaned_congress_data <- congress_data |> 
  as_tibble() |>
  filter(job.name == "Representative") |>
  filter(congressAffiliation.congress.congressNumber > 30)

congresses <- cleaned_congress_data$congressAffiliation.congress.congressNumber |> unique() |> sort()

calculate_retentions_america <- function(number, dataset, order=1){
  names_first_parliament <- dataset |>
    filter(congressAffiliation.congress.congressNumber == congresses[number]) |>
    select(document.id) |>
    pull()
  
  names_next <- dataset |>
    filter(congressAffiliation.congress.congressNumber == congresses[number+order*2]) |>
    select(document.id) |>
    pull() |> 
    unique()
  
  retention_rate <- sum(is.element(names_next, names_first_parliament))/length(names_first_parliament)
  out <- tibble(parliament = congresses[number], rr = retention_rate)
}   

retentions1 <- map(1:(length(congresses)-1), ~ calculate_retentions_america(.x, cleaned_congress_data, 1)) |>
  list_rbind()
retentions2 <- map(1:(length(congresses)-1), ~ calculate_retentions_america(.x, cleaned_congress_data, 2)) |>
  list_rbind()
retentions_america <- left_join(retentions1, retentions2, by='parliament') |>
  left_join(congress_dates, by = c('parliament'='congressAffiliation.congress.congressNumber'))

calculate_hmt_america <- function(row, df){
  docid <- row$document.id
  arrayidx <- row$array.index
  
  rows <- df |>
    filter(document.id == docid, array.index > arrayidx) |>
    nrow()
  
  floor(rows)
}

cleaned_congress_data <- cleaned_congress_data |>
  rowwise() |>
  mutate(hmt = calculate_hmt_america(cur_data(), cleaned_congress_data))

app_america <- cleaned_congress_data |>
  group_by(congressAffiliation.congress.congressNumber, congressAffiliation.congress.startDate) |>
  summarize(hmt = mean(hmt)) |>
  arrange(congressAffiliation.congress.congressNumber) |>
  ungroup()

# Put all the apps and retentions together
retentions_america <- retentions_america |>
  mutate(parliament = paste(parliament, congressAffiliation.congress.startDate)) |>
  select(-c(congressAffiliation.congress.startDate)) |>
  mutate(country = "United States")

retentions_france <- retentions_france |>
  mutate(country = "France")

retentions <- retentions |>
  mutate(country = "Netherlands")

nl_fr_us <- bind_rows(retentions, retentions_france, retentions_america) |>
  mutate(date = str_extract(parliament, "\\d{4}"))

plot1 <- nl_fr_us |>
  filter(country != "United States" | date != 2021) |>
  mutate(date = as.Date(date, format="%Y")) |>
  ggplot(aes(x=date, group=country, color=country, y = rr.x)) +
  geom_line() +
  theme_bw() +
  ggtitle("Parliamentary Retention Rates") +
  scale_color_colorblind("Country") +
  theme(legend.position="none") +
  ylab("Retention Rate (%)") +
  scale_x_date(NULL,
    breaks = scales::date_breaks("20 years"),
    labels = scales::date_format("%Y")
  )

app <- app |> mutate(date = str_extract(url, "\\d{4}")) |> select(hmt, date) |> mutate(pays="Netherlands")
app_france <- app_france |> mutate(date = str_extract(assembly_name, "\\d{4}")) |> select(hmt, date) |> mutate(pays="France")
app_america <- app_america |> mutate(date = str_extract(congressAffiliation.congress.startDate, "\\d{4}"))  |> select(hmt, date) |> mutate(pays="United States")
app_together <- bind_rows(app, app_france, app_america)

plot2 <- app_together |>
  filter(date < 2010) |>
  mutate(date = as.Date(date, format = "%Y")) |>
  ggplot(aes(x=date, group=pays, color=pays, y=hmt)) +
  geom_line() +
  theme_bw() +
  ggtitle("Avg. Count of Reelections") +
  scale_color_colorblind("Country") +
  ylab("No. of Relections") +
  scale_x_date(NULL,
               breaks = seq(as.Date("1860-01-01"), as.Date("2000-01-01"), by = "20 years"),
               labels = scales::date_format("%Y"))

total_plot <- plot1 + plot2

ggsave("./figures/graph_dynamic_retention.png", total_plot, width=10, height=5)
