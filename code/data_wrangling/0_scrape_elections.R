library(rvest)
library(tidyverse)
library(stringr)

urls <- paste0('https://resources.huygens.knaw.nl/verkiezingentweedekamer/databank/uitslag_per_verkiezing?uitslag_ID=',
               1:3000)

scrape_info <- function(one_page){
  page <- read_html(one_page)
  
  if(!str_detect(html_text(page), 'geen uitslagen gevonden')){
      
    table1 <- page |> 
      rvest::html_element('table.horizontal') |> 
      html_table() |> 
      select(X1, X3) |> 
      filter(X1 != "") |> 
      pivot_wider(names_from = X1, values_from = X3) |>
      janitor::clean_names()
    
    table2 <- page |>
      rvest::html_elements('table.vertical') |> 
      html_table(header = T) |> 
      as.data.frame() |>
      janitor::clean_names()
    
    dataset <- bind_cols(table2, table1)
    
    return(dataset)
    
  } 
  
}

data <- map(urls, ~ scrape_info(.x))

interm <- data[!map_lgl(data, is.null)]
interm2 <- map(interm, ~ .x |> mutate(across(everything(), as.character)))

final <- interm2 |> reduce(bind_rows)

final |> 
  write_csv2('./data/interim_data/election_results_details_new.csv')



# scrape the government color:
url <- 'https://nl.wikipedia.org/wiki/Lijst_van_Nederlandse_kabinetten'
table <- read_html(url) |>
  html_table() |>
  pluck(1)

government_color <- table |> 
  select(Partijen, Aantreden, Aftreden) |>
  mutate(Aantreden = dmy(Aantreden, locale = 'nl_NL.UTF-8'),
         Aftreden = dmy(Aftreden, locale =  'nl_NL.UTF-8')) |>
  mutate(category_government = case_when(
    str_detect(Partijen, "Conservatief / liberaal") ~ "confessional liberal",
    Partijen == "Conservatief" ~ "confessional",
    Partijen == "Liberaal" ~ "liberal",
    Partijen == "Christelijk" ~ "confessional",
    str_detect(Partijen, "RKSP") ~ "confessional",
    str_detect(Partijen, "ARP") ~ "confessional",
    str_detect(Partijen, "liberaal|Liberaal") ~ "liberal"
    
  )) |>
  filter(row_number() < 28)

write_csv2(government_color, './data/election_data/government_color.csv')
