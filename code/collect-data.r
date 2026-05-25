# Libraries
library(pacman)
p_load(tidyverse, jsonlite, httr, FAOSTAT)

# ----- IDENTIFICATION OF COUNTRIES AND YEARS OF INTEREST -----
countries <- c("Chile", "Uruguay", "Colombia")
start_year <- 2000
end_year <- 2026

# ----- COLLECT COVID-19 VACCINATION DATA FROM OWID -----
# FULL CITATION: "Official data collated by Our World in Data (2024); World Health Organisation (2025); Population based on various sources (2024) – with major processing by Our World in Data. “Share of people who completed the initial COVID-19 vaccination protocol” [dataset]. Official data collated by Our World in Data, “COVID-19, vaccinations”; World Health Organisation, “COVID-19, vaccinations (WHO)”; Various sources, “Population” [original data]. Retrieved May 24, 2026 from https://archive.ourworldindata.org/20260518-090244/grapher/share-people-fully-vaccinated-covid.html (archived on May 18, 2026)."
# BELOW-FIGURE CITATION: "Official data collated by Our World in Data (2024); World Health Organisation (2025); Population based on various sources (2024) – with major processing by Our World in Data"

url_OWID <- "https://ourworldindata.org/grapher/share-people-fully-vaccinated-covid.csv?v=1&csvType=full&useColumnShortNames=true"
covid_vacc_data <- read_csv(url_OWID) %>%
    filter(entity %in% countries & people_fully_vaccinated_per_hundred >= 1) %>% # Filter to not include a weird 0 outlier that refused to leave with !(is.na()) and >= 0
    select(country = entity, day, people_fully_vaccinated_per_hundred) %>% # Then, select last value each year for each country
    group_by(country, year = year(day)) %>%
    summarise(people_fully_COVID_vaccinated_per_hundred = last(people_fully_vaccinated_per_hundred)) %>%
    mutate(year = as.numeric(year),
           country = tolower(country)) %>%
    ungroup()


# ----- COLLECT FOOD-RELATED DATA FROM FAOSTAT -----
# FULL CITATION: “FAO. [2026 (April 29, 2026)]. FAOSTAT: Suite of Food Security Indicators AND Consumer Food Prices. Accessed on May 24 2026. [https://www.fao.org/faostat/en/#data] Licence: CC-BY-4.0.”
access_token <- "eyJraWQiOiJVSFE2dmwrekFTaGRpSGpsOFFSK0d2ZW13RWIzSjZNdytYNTRURXZtNUNJPSIsImFsZyI6IlJTMjU2In0.eyJzdWIiOiIzMjU1ZTQ2NC0yMGYxLTcwZGItOWQ1My00YTY2ODUyODhlNDMiLCJpc3MiOiJodHRwczpcL1wvY29nbml0by1pZHAuZXUtd2VzdC0xLmFtYXpvbmF3cy5jb21cL2V1LXdlc3QtMV9iTkVMTk9DMnYiLCJ2ZXJzaW9uIjoyLCJjbGllbnRfaWQiOiIyY3NsdHNpZ2FvODVpdmhwNm9qcDFhaWM3byIsIm9yaWdpbl9qdGkiOiJkNGFjYWVkMy01MGVmLTRkNzYtYmEwMy00YjdiZDcxODRiZTEiLCJldmVudF9pZCI6IjkxYmI4NmUxLTRkNzUtNGVlNC1iM2ZkLTZhMzBmMmI3ZGI3MyIsInRva2VuX3VzZSI6ImFjY2VzcyIsInNjb3BlIjoiYXdzLmNvZ25pdG8uc2lnbmluLnVzZXIuYWRtaW4gcGhvbmUgb3BlbmlkIHByb2ZpbGUgZW1haWwiLCJhdXRoX3RpbWUiOjE3Nzk2OTI1OTcsImV4cCI6MTc3OTcwMDgyMywiaWF0IjoxNzc5Njk3MjIzLCJqdGkiOiJkNjY4YjY1My01ZDhiLTQ2YzAtOWQyNC1kZWM0NmRlZWRlMjMiLCJ1c2VybmFtZSI6InJicml0b3J1aXoifQ.CZyKDDijSDS0be1ufvtJh41JQjUqZeFNg0GK04KVQitwoY1bE7DbB_8G7qTRA9Iyq5YK7sV8V4dRkLGrkCSBErUcuLLf28I8gFjPikuaaaCEBLueaqZuM4431agxJscvdMGIvof6uKDpYII-SE_z1YRqLA9i6k_FLFXWd2OqEvgrS-lf9rQfDtqq6QSblEV6Hs3ZD2G96yh5cYES9O_4X82XF5TA_5-rTgziUIlYSaBN7F2wuXz2zN15WHHAWXOojcW_eCG_KAJ1nzfGWPv85LY5DmlqprEQHEX1Dr5h94-0bCVe7RQxfJBxmA55Yk1ftEZIoLV4ANCnZ4jQn8SqHQ" # Replace with your own, acquired through https://www.fao.org/faostat/en/#developer-portal

# ------- Obesity indicator, defined as "Percentage of adults ages 18 and over whose Body Mass Index (BMI) is more than 30 kg/m2."
url_obesity <- "https://faostatservices.fao.org/api/v1/en/data/FS?area=40%2C44%2C234&area_cs=M49&element=6210%2C6120&item=21042&year3=20003%2C20013%2C20023%2C20033%2C20043%2C20053%2C20063%2C20073%2C20083%2C20093%2C20103%2C20113%2C20123%2C20133%2C20143%2C20153%2C20163%2C20173%2C20183%2C20193%2C20203%2C20213%2C20223%2C20233%2C20243%2C20253&show_codes=true&show_unit=true&show_flags=true&show_notes=true&null_values=false&output_type=objects&caching=false"
response <- GET(
  url = url_obesity,
  add_headers(Authorization = paste("Bearer", access_token))
)
obesity_data <- fromJSON(content(response, as = "text", encoding = "UTF-8"))
obesity_data <- obesity_data$data %>%
                select(country = Area, year = Year, obesity_prevalence_by100 = Value) %>%
                mutate(country = tolower(country))

# ------- Undernourishment prevalence indicator, defined as "The prevalence of undernourishment expresses the probability that a randomly selected individual from the population consumes an amount of calories that is insufficient to cover her/his energy requirement for an active and healthy life. The indicator is computed by comparing a probability distribution of habitual daily dietary energy consumption with a threshold level called the minimum dietary energy Requirement. Both are based on the notion of an average individual in the reference population."
url_undernou <- "https://faostatservices.fao.org/api/v1/en/data/FS?area=40%2C44%2C234&area_cs=M49&element=6210%2C6120&item=21004&year3=20003%2C20013%2C20023%2C20033%2C20043%2C20053%2C20063%2C20073%2C20083%2C20093%2C20103%2C20113%2C20123%2C20133%2C20143%2C20153%2C20163%2C20173%2C20183%2C20193%2C20203%2C20213%2C20223%2C20233%2C20243%2C20253&show_codes=true&show_unit=true&show_flags=true&show_notes=true&null_values=false&output_type=objects&caching=false"
response <- GET(
  url = url_undernou,
  add_headers(Authorization = paste("Bearer", access_token))
)
undernou_data <- fromJSON(content(response, as = "text", encoding = "UTF-8"))
undernou_data <- undernou_data$data %>%
                 select(country = Area, year = Year, undernourishment_prevalence_by100 = Value) %>%
                 mutate(undernourishment_prevalence_by100 = case_when(
                   undernourishment_prevalence_by100 == "<2.5" ~ 2.3, # Replace the "<2.5" value with 2.3, to identify it as "less than 2.5" but not as NA
                   TRUE ~ as.numeric(undernourishment_prevalence_by100)),
                        middle_year_three_year_average = (as.numeric(str_extract(year, "^\\d{4}")) + 1)
                        )

# ------- Prevalence of moderate and severe food insecurity indicator, defined as "The prevalence of moderate or severe food insecurity is an estimate of the percentage of people in the population who live in households classified as moderately or severely food insecure. The assessment is conducted using data collected with the Food Insecurity Experience Scale or a compatible experience-based food security measurement questionnaire (such as the HFSSM). The probability to be food insecure is estimated using the one-parameter logistic Item Response Theory model (the Rasch model) and thresholds for classification are made cross country comparable by calibrating the metrics obtained in each country against the FIES global reference scale, maintained by FAO. The threshold to classify "moderate or severe" food insecurity corresponds to the severity associated with the item "having to eat less" on the global FIES scale. In simpler terms, a household is classified as moderately or severely food insecure when at least one adult in the household has reported to have been exposed, at times during the year, to low quality diets and might have been forced to also reduce the quantity of food they would normally eat because of a lack of money or other resources. It is an indicator of lack of food access."
url_foodinsec <- "https://faostatservices.fao.org/api/v1/en/data/FS?area=40%2C44%2C234&area_cs=M49&element=6120&item=21009&year3=20003%2C20013%2C20023%2C20033%2C20043%2C20053%2C20063%2C20073%2C20083%2C20093%2C20103%2C20113%2C20123%2C20133%2C20143%2C20153%2C20163%2C20173%2C20183%2C20193%2C20203%2C20213%2C20223%2C20233%2C20243%2C20253&show_codes=true&show_unit=true&show_flags=true&show_notes=true&null_values=false&output_type=objects&caching=false"
response <- GET(
  url = url_foodinsec,
  add_headers(Authorization = paste("Bearer", access_token))
)
foodinsec_data <- fromJSON(content(response, as = "text", encoding = "UTF-8"))
foodinsec_data <- foodinsec_data$data %>%
                filter(Item == "Prevalence of moderate or severe food insecurity in the total population (percent) (3-year average)" & !is.na(Value)) %>%
                select(country = Area, year = Year, severe_and_moderate_food_insecurity_prevalence_by100 = Value)

# ------- Consumer food price index, defined as "The Food CPI measures the change over time in the general level of prices of food and non-alcoholic beverage items that households acquire, use or pay for consumption. This is done by measuring the cost of purchasing a fixed basket of consumer food and beverage of constant quality and similar characteristics, with the products in the basket being selected to be representative of households’ expenditure during a specified period."
url_foodprice <- "https://faostatservices.fao.org/api/v1/en/data/CP?area=40%2C44%2C234&area_cs=M49&year=2000%2C2001%2C2002%2C2003%2C2004%2C2005%2C2006%2C2007%2C2008%2C2009%2C2010%2C2011%2C2012%2C2013%2C2014%2C2015%2C2016%2C2017%2C2018%2C2019%2C2020%2C2021%2C2022%2C2023%2C2024%2C2025&item=23013&month=7004%2C7008%2C7012%2C7002%2C7001%2C7007%2C7006%2C7003%2C7005%2C7011%2C7010%2C7009&element=6120&show_codes=true&show_unit=true&show_flags=true&show_notes=true&null_values=false&output_type=objects&caching=false"
response <- GET(
  url = url_foodprice,
  add_headers(Authorization = paste("Bearer", access_token))
)
foodprice_data <- fromJSON(content(response, as = "text", encoding = "UTF-8"))
foodprice_data <- foodprice_data$data %>%
                filter(!is.na(Value) & Months == "July") %>% # Took July as fixed month because Chile gets only there, but Colombia and Uruguay go until September. All have July, therefore used it.
                select(country = Area, year = Year, foodprice_index_base2015 = Value) %>%
                mutate(year = as.numeric(year),
                       country = tolower(country),
                       foodprice_index_base2015 = as.numeric(foodprice_index_base2015),
                       yearly_foodprice_inflation_rate_basejuly = (foodprice_index_base2015 / lag(foodprice_index_base2015) - 1) * 100) # Calculate annual variation of food price index, as inflation rate


# ----- COLLECT ILOSTAT DATA ON AVERAGE MONTHLY EARNINGS PER COUNTRY AND YEAR IN PPP DOLLARS -----
# COLLECTED FROM "https://ilostat.ilo.org/topics/wages/#methods", WITH GUIDANCE FROM HERE "https://ilostat.ilo.org/methods/concepts-and-definitions/description-wages-and-working-time-statistics/"
# Defined as "The concept of earnings, as applied in wage statistics, relates to gross remuneration in cash and in kind paid to employees, as a rule at regular intervals, for time worked or work done together with remuneration for time not worked, such as annual vacation, other type of paid leave or holidays. Earnings exclude employers’ contributions in respect of their employees paid to social security and pension schemes and also the benefits received by employees under these schemes. Earnings also exclude severance and termination pay. For international comparability purposes, statistics of earnings should relate to employees’gross remuneration, i.e. the total before any deductions are made by the employer in respect of taxes, contributions of employees to social security and pension schemes, life insurance premiums, union dues and other obligations of employees"
# In "https://www.ilo.org/sites/default/files/wcmsp5/groups/public/%40dgreports/%40stat/documents/publication/wcms_647109.pdf" page 21.
url_earnings <- "https://rplumber.ilo.org/data/indicator?id=EAR_EMTA_SEX_CUR_NB_A&type=label&classif1=CUR_TYPE_PPP&latestyear=TRUE&format=.csv&cmd=MCSdatpipetidyr::pivot_wider(id_colsASc(ref_area.label,time),names_fromASc(sex.label),values_fromASobs_value)piperename(AreaASref_area.label,YearAStime)&v=1779699251913"
earnings_data <- read_csv(url_earnings) %>%
                filter(Area %in% countries) %>%
                select(country = Area, year = Year, average_monthly_earnings_ppp_dollars = Total, womans_avr_monthly_earnings_ppp_dollars = Female) %>% # Available as "Total" and for each sex ("Male", "Female", "Other")
                mutate(country = tolower(country),
                       year = as.numeric(year))

# ----- COLLECT LANDMATRIX DATA ON ACQUISITIONS -----
deals_ID <- read_csv2("code/land-matrix/temp/deals.csv") %>%
                filter(`Target country` %in% countries) %>% # Filter to include only cases of interest for final edition of the paper
                select(ID = `Deal ID`,
                       year = `Created at`,
                       last_update = `Fully updated`,
                       purchase_price = `Purchase price`,
                       purchase_currency = `Purchase price currency`,
                       comm_consultation = `Community consultation`,
                       comm_reaction = `Community reaction`,
                       comm_land_conflict = `Presence of land conflicts`
                        ) %>%
                mutate(year = as.numeric(str_sub(year, 1, 4)),
                       last_update = as.numeric(str_sub(last_update, 1, 4))) %>%
                filter(year >= start_year & year <= end_year) # Filter to include only cases of

landmat_data <- read_csv2("data/landmatrix_data.csv") %>% # Previously downloaded by https://datahub.io/core/land-matrix through the codes available at "code/land-matrix" Github-forked folder
                filter(`Target Country` %in% countries) %>% # Filter to include only cases of interest for final edition of the paper
                select(ID = `Deal Number`, 
                       objective_country = `Target Country`,
                       investor_country1 = `Investor Country 1`,
                          investor_country2 = `Investor Country 2`,
                            investor_country3 = `Investor Country 3`,
                       investor_sector1 = `Inv. Sector 1`,
                          investor_sector2 = `Inv. Sector 2`,
                            investor_sector3 = `Inv. Sector 3`,
                       size_ha = Hectares) %>%
                mutate(objective_country = tolower(objective_country),
                       investor_country1 = tolower(investor_country1),
                       investor_country2 = tolower(investor_country2),
                       investor_country3 = tolower(investor_country3),
                       investor_sector1 = tolower(investor_sector1),
                       investor_sector2 = tolower(investor_sector2),
                       investor_sector3 = tolower(investor_sector3)) %>%
                left_join(deals_ID, by = "ID") %>%
                filter(year >= start_year & year <= end_year) # Filter to include only cases of interest for final edition of the paper

sum_acquired_land <- landmat_data %>% # Per country and year, sum the total acquired land in hectares and total acquired by other countries (investor_country1, investor_country2, investor_country3) and by sectors (investor_sector1, investor_sector2, investor_sector3)
                group_by(objective_country, year) %>%
                summarise(total_acquired_land_ha = sum(size_ha, na.rm = TRUE),
                          total_landdeals = n(),
                          landdeals_involving_othercountries = sum(
                                                            (investor_country1 != objective_country) | 
                                                            (investor_country2 != objective_country) | 
                                                            (investor_country3 != objective_country), 
                                                              na.rm = TRUE
                                                               ),
                          ) %>%
                ungroup() %>%
                rename(country = objective_country)

# ----- COLLECT OPENSTREETMAP DATA PROCESSED BEFORE -----
osm_map_data <- read_csv("data/osm_data.csv") %>% # Previously downloaded through the codes available at "code/openstreetmap" folder
                filter(country %in% tolower(countries)) # Filter to include only cases of interest for final edition of the paper

osm_data <- osm_map_data %>%
                group_by(country, year) %>% # Then remove duplicates
                distinct() %>%
                summarise(food_outlets = n()) %>%
                ungroup()


# ----- SAVE DATASET BYPRODUCTS AS CSV -----
write_csv(covid_vacc_data, "data/covid_vacc_data.csv")
write_csv(obesity_data, "data/obesity_data.csv")
write_csv(undernou_data, "data/undernou_data.csv")
write_csv(foodinsec_data, "data/foodinsec_data.csv")
write_csv(foodprice_data, "data/foodprice_data.csv")
write_csv(earnings_data, "data/earnings_data.csv")

# ----- ADAPTATION OF UNDERNOURISHMENT YEAR DATA, AS IT WAS TRANSFORMED FROM THREE YEAR AVERAGES TO MIDDLE YEAR OF THE AVERAGE, TO BE ABLE TO JOIN WITH OTHER DATASETS -----
# ----- ALSO COUNTRYNAME TO LOWER
# ALSO remember that 2.3 == less than 2.5, so it's basically lower than that but unknown
undernou_data <- undernou_data %>%
                mutate(year = as.numeric(middle_year_three_year_average),
                       country = tolower(country)) %>%
                select(-middle_year_three_year_average)

# ----- ADAPTATION OF OBESITY DATA YEAR CORRECT TYPE (NUMERIC) AND COUNTRYNAME TO LOWER -----
obesity_data <- obesity_data %>%
                mutate(year = as.numeric(year))

# ----- ADAPTATION OF FOOD INSECURITY DATA YEAR CORRECT TYPE (NUMERIC) AND COUNTRYNAME TO LOWER -----
foodinsec_data <- foodinsec_data %>%
                mutate(year = as.numeric(year),
                       country = tolower(country))


# ----- JOIN ALL DATASETS INTO A SINGLE ONE -----
total_data <- osm_data %>%
                full_join(covid_vacc_data, by = c("country", "year")) %>%
                full_join(obesity_data, by = c("country", "year")) %>%
                full_join(undernou_data, by = c("country", "year")) %>%
                full_join(foodinsec_data, by = c("country", "year")) %>%
                full_join(foodprice_data, by = c("country", "year")) %>%
                full_join(sum_acquired_land, by = c("country", "year")) %>%
                full_join(earnings_data, by = c("country", "year")) %>%
              filter(year >= start_year & year <= end_year) # Filter to include only cases of interest for final edition of the paper


write_csv(total_data, "data/total_data.csv")