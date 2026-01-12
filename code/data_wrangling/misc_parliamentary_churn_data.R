# parliamentary_churn_data
library(tidyverse)
library(rvest)
library(lubridate)

# Tweede Kamers met Tabellen
tk1850 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1850-1852'
tk1852 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1852-1853'
tk1853 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1853-1854'
tk1854 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1854-1856'
tk1856 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1856-1858'
tk1858 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1858-1860'
tk1860 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1860-1862'
tk1862 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1862-1864'
tk1864 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1864-1866'
tk1866 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1866_(sep)'
tk18662 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1866-1868'
tk1868 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1868-1869'
tk1869 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1869-1871'
tk1871 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1871-1873'
tk1873 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1873-1875'
tk1875 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1875-1877'
tk1877 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1877-1879'
tk1879 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1879-1881'
tk1881 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1881-1883'
tk1883 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1883-1884'
tk1884 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1884-1886'
tk1886 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1886-1887'
tk1887 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1887-1888'
# Eerste met 100 leden en 4 jaar
tk1888 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1888-1891'
tk1891 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1891-1894'
tk1894 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1894-1897'
tk1897 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1897-1901'

# Tweede Kamer met Puntjes
tk1901 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1901-1905'
tk1905 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1905-1909'
tk1909 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1909-1913'
tk1913 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1909-1913'
tk1917 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1913-1917'
tk1918 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1918-1922'
tk1922 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1922-1925'
tk1925 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1925-1929'
tk1929 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1929-1933'
tk1933 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1933-1937'
tk1946 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1946-1948'
tk1948 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1948-1952'
tk1952 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1952-1956'
tk1956 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1956-1959'
tk1959 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1959-1963'
tk1963 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1963-1967'
tk1967 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1967-1971'
tk1971 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1971-1972'
tk1972 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1972-1977'
tk1981 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1981-1982'
tk1982 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1982-1986'
tk1986 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1986-1989'
tk1989 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1989-1994'
tk1994 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1994-1998'
tk1998 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1998-2002'
tk2002 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_2002-2003'
tk2003 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_2003-2006'
tk2006 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_2006-2010'
tk2010 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_2010-2012'

# Exception - Tables
tk1937 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1937-1946'
tk1977 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_1977-1981'
tk2012 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_2012-2017'
tk2017 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_2017-2021' # Exception to Exception
tk2021 <- 'https://nl.wikipedia.org/wiki/Lijst_van_Tweede_Kamerleden_2021-2023'

# Everything together in list
tabellen <- list(tk1850, tk1852, tk1853, tk1854, tk1856, tk1858, tk1860, tk1862,
                 tk1864, tk1866, tk18662, tk1868, tk1869, tk1871, tk1873, tk1875,
                 tk1877, tk1879, tk1881, tk1883, tk1884, tk1886, tk1887, tk1888,
                 tk1891, tk1894, tk1897)
puntjes <- list(tk1901, tk1905, tk1909, tk1913, tk1917, tk1918, tk1922, tk1925, tk1929, tk1933,
                tk1946, tk1948, tk1952, tk1956, tk1959, tk1963, tk1967, tk1971, tk1972,
                tk1981, tk1982, tk1986, tk1989, tk1994, tk1998, tk2002, tk2003, tk2006, tk2010)

# Scrape Tabellen
data_tabellen <- map(tabellen, ~ {
  
  url <- .x
  
  names <- .x |> 
    read_html() |>
    html_elements('table:nth-of-type(1) tr td:nth-of-type(1) a') |>
    html_text2()
  
  out <- tibble(naam=names, url=url)
  
  return(out)
})

# Tables -Exception Do this separately
data_1937_1977_2012_2021 <- map(list(tk1937, tk1977, tk2012, tk2021),
                                ~ tibble(naam = .x |> 
                                           read_html() |> 
                                           html_elements('table:nth-of-type(1) tr a') |>
                                           html_text2(),
                                         url = .x))

# Tables - Exception to Exception - Also this separately
data_2017 <- tibble(naam = tk2017 |>
                      read_html() |>
                      html_elements('table.wikitable tr td:nth-of-type(1) a') |>
                      html_text2(), url = tk2017)

data_tabellen <- c(data_tabellen, data_1937_1977_2012_2021, list(data_2017))
# Scrape Puntjes
#data_puntjes <- map(puntjes, ~ .x |> 
scrape_puntjes <- function(page){
  
  data <- page |>
    read_html() |>
    html_elements("div.mw-parser-output ul li, div.mw-parser-output span:contains('Bijzonderheden')") |>
    html_text2()
  
  if(length(which(str_detect(data, "Bijzonderheden"))) > 0){
    bijzonderheden <- which(str_detect(data, "Bijzonderheden"))[1]
    data_final <- data[1:(bijzonderheden-1)]
  } else { data_final <- data }
  
  data_final_cleaned <- data_final |> 
    str_remove_all("\\[\\d+\\]") |>
    str_remove_all(",.*")
  
  out <- tibble(naam = data_final_cleaned, url = page)
  
  return(out)
}

data_puntjes <- map(puntjes, scrape_puntjes)

# Clean the data
data_puntjes_cleaned <- data_puntjes |>
  list_rbind()

data_tabellen_cleaned <- data_tabellen |>
  list_rbind()

all_together <- bind_rows(data_puntjes_cleaned, data_tabellen_cleaned) |> 
  unique() |>
  arrange(url) |>
  filter(!str_detect(naam, "\\[.*]"), !str_detect(naam, "[0-9]"))

all_together <- all_together |>
  mutate(rownumber = row_number(), end_year = as.numeric(str_extract(url, "\\d{4}")))

# Use the candidates dataset to find out how many times you were elected
# I want to know how much the average parliamentarian was elected AFTER this parliament
find_hmt <- function(row, df){
  name <- row$naam
  rn <- row$rownumber
  
  a <- df |> filter(naam == name, rownumber > rn, end_year <= 1887) |> nrow()
  howmanytimes_before87 <- floor(a/2)
  howmanytimes_after87 <- df |> filter(naam == name, rownumber > rn, end_year > 1887) |> nrow()
  
  return(howmanytimes_before87 + howmanytimes_after87)
}

# Compute how many times elected
all_together <- all_together |>
  rowwise() |>
  mutate(howmanytimes = find_hmt(cur_data(), all_together))

write_csv2(all_together, "./data/candidate_data/parliament_churn.csv")


# French Assemblee Nationale Data:
library(selenider); library(rvest)
session <- selenider_session()
session$driver$view()
open_url('https://www2.assemblee-nationale.fr/sycomore/recherche')
out <- list()
out <- map(1:36, ~ {
  element <- s(css="#legislature_chzn > a:nth-child(1)") 
  print(.x)
  for(i in 1:(26+.x)){
    element |> elem_send_keys(keys$down)
  }
  element |> elem_send_keys(keys$enter)
  # Extract the assembly name
  assembly <- element |> elem_text()
  
  element <- s(css="input.btn.btn-primary")
  Sys.sleep(2)
  element |> elem_click()
  Sys.sleep(3)
  table <- session |> get_page_source() |>
    html_elements('table') |>
    html_table() |>
    pluck(1) |>
    mutate(assembly_name = assembly)
  element <- s(css="div.bottommargin.pagination-bootstrap ul li a[data-uri-init='']")
  element |> elem_click()
  Sys.sleep(3)
  table2 <- session |> get_page_source() |>
    html_elements('table') |>
    html_table() |>
    pluck(1) |>
    mutate(assembly_name = assembly)
  Sys.sleep(3)
  out <- bind_rows(out, table, table2)
  open_url('http://www2.assemblee-nationale.fr/sycomore/recherche')
  return(out)
  })

session$driver$close()

everything <- out |> 
  list_rbind() |>
  distinct() |>
  mutate(rn = row_number())

# How many times for the Assemblee Nationale Data:
howmanytimes <- function(row, df){
  naam <- row$Nom
  rownumb <- row$rn
  df |>
    filter(Nom == naam, rn > rownumb) |>
    nrow()
}

everything_final <- everything |>
  rowwise() |>
  mutate(howmanytimes = howmanytimes(cur_data(), everything))

write_csv2(everything_final, "./data/candidate_data/parliament_churn_france.csv")
