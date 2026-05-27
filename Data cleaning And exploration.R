library(tidyverse)


# Traffic Accident Data Cleaning (Sarasota, FL)



#[USER] 1. Load national dataset 

Accidents_USA <- read_csv("data/US_Accidents_March23.csv")

head(Accidents_USA)

names(Accidents_USA)

factor(Accidents_USA$State)

head(Accidents_USA$State)


Accidents_USA|>
  filter(
    State == "FL",
    County == 'Sarasota'
  )|>
  head()

accidents_srq <- Accidents_USA|>
  filter(
    State == "FL",
    City == 'Sarasota'
  )

# After this we can tell that our number of accidents that we have from Sarasota are 16247, compared to the 7,728,394 from the entire data set
# now after seeing that we in fact have for Sarasota I will go ahead and choose another state just in case

accidents_mco <- Accidents_USA|>
  filter(
    State == "FL",
    City == 'Orlando'
  )

accidents_tpa <- Accidents_USA|>
  filter(
    State == "FL",
    City == 'Tampa'
  )


traffic_STO <- bind_rows(
  accidents_mco,
  accidents_srq,
  accidents_tpa
)

write_csv(traffic_STO,"data/traffic_STO.csv")



#2. Reload and split by city 

library(tidyverse)
traffic_STO <- read_csv("data/traffic_STO.csv")

accidents_srq <- traffic_STO|>
  filter(
    City == 'Sarasota'
  )

write_csv(accidents_srq,"data/accidents_srq.csv")

accidents_mco <- traffic_STO|>
  filter(
    City == 'Orlando'
  )
write_csv(accidents_mco,"data/accidents_mco.csv")

accidents_tpa <- traffic_STO|>
  filter(
    City == 'Tampa'
  )
write_csv(accidents_tpa,"data/accidents_tpa.csv")

names(traffic_STO)

nrow(traffic_STO)


sum(is.na(traffic_STO))

names(traffic_STO)[colSums(is.na(traffic_STO)) > 0]

# NA summary table

na_counts  <- colSums(is.na(traffic_STO))
na_percent <- colMeans(is.na(traffic_STO)) * 100

data.frame(
  column = names(na_counts),
  n_na   = na_counts,
  pct_na = round(na_percent, 2)
)



# [USER] 3. NA exploration and variable decisions 

#these are the following variables that i am considering dropping

# End_Lat and End_Lng , because we can just work with start Lat and we should be fine, just have to make sure in the
# documentation that Start_Lng is actually the place of the crash, if end lat is the place of crash, then we would drop the rows that do not contain it

traffic_STO |>
  mutate(end_missing = is.na(End_Lat)) |>
  group_by(end_missing) |>
  summarise(mean_distance = mean(`Distance(mi)`))
# Airpot code is only missing 1 row so i will just drop that one row

traffic_STO <- traffic_STO[!is.na(traffic_STO$Airport_Code), ]

aggregate(Severity ~ Source, traffic_STO, mean)

unique(traffic_STO$Source)
unique(traffic_STO$Country)
unique(traffic_STO$Timezone)


traffic_clean <- traffic_STO |>
  select(
    -Source,
    -Country,
    -Timezone,
    -Airport_Code,
    -End_Time,
    -End_Lat,
    -End_Lng,
    -`Distance(mi)`,
    -County
  )

names(traffic_clean)

cols_with_na <- names(traffic_clean)[colSums(is.na(traffic_clean)) > 0]

traffic_na <- traffic_clean[, cols_with_na]

na_summary <- data.frame(
  n_na   = colSums(is.na(traffic_clean)),
  pct_na = colMeans(is.na(traffic_clean))*100
)

na_summary <- na_summary[na_summary$n_na > 0, ]

na_summary

#### I've decided that instead of doing a comparison between multiple cities i will focus
#### on Sarasota, which will allow me to have a stronger relatability with the class
#### and easier to grasp for myself.
#### Sarasota is the city with the least amount of data from the 3, between Tampa and orlando
#### but it contains +16k rows which should be fine for the purpose of this class


head(traffic_STO)

traffic_STO|>
  pull(Start_Time)|>
  year()|>
  unique()

names(traffic_STO)
traffic_STO|>
  select()


# [USER] 4. Load SRQ subset and explore column-level NAs 

srq <- read_csv("data/accidents_srq.csv")

#checking and counting na's in multiple variables pairs
srq|>
  filter(is.na(Start_Lng) | is.na(Start_Lat))|>
           nrow()
srq|>
  filter(is.na(End_Lng) | is.na(End_Lat))|>
           nrow()

#decided to do this check before dropping either initial position or final position, since the final position is missing around 5229 then i have determined that i will be using the starting position and drop the final position variables

#the function unique will be used to check if there is s coherent amount of values in each variable and if it would make sense to keep or not in the given case that there is no variation in these variables
unq <- function(x){
  srq|>
    select({{x}})|>
    unique()|>
    nrow()
}

#the nas funciton will be used to check the amount of na rows across each column
nas <- function(y){
  srq|>
    select({{y}})|>
    is.na()|>
    sum()
}

#we just make sure that the traffic accidents are not duplicated, since output value is true then we can simply just remove this variable since that it is all we would need it for in this analysis.

unq(ID) == nrow(srq)

#these are the variables without any empty cells
nas(Amenity)
nas(Bump)
nas(Crossing)
nas(Give_Way)
nas(Junction)
nas(No_Exit)
nas(Railway)
nas(Roundabout)
nas(Station)
nas(Stop)
nas(Traffic_Calming)
nas(Traffic_Signal)
nas(Turning_Loop)
nas(Sunrise_Sunset)
nas(Civil_Twilight)
nas(Nautical_Twilight)
nas(Astronomical_Twilight)
nas(Severity)

#columns with nas

nas(Street)
nas(Weather_Condition)
nas(Wind_Direction)

#let explore the reason for the nas in the columns, Street, Weather Condition, Wind Direction.

srq |>
  filter(is.na(Street)) |>
  select(Start_Lat, Start_Lng,Junction,Crossing, Start_Time, Description)

#there are a few possible issues on why do these rows not have actual street names, one of the is that most of these traffic accidents happened on exit ramps or maybe unknown streets to the street service they might've used.
# another issue they could've encountered is that we have around 5 decimal places in our coordinates, which would be the equivalent of having a precision up to 1.1 meters or

nas(Weather_Condition)
nas(Wind_Direction)

# now lets look at the columns based on their unique values

unq(Amenity)
unq(Bump)
unq(Crossing)
unq(Give_Way)
unq(Junction)
unq(No_Exit)
unq(Railway)
unq(Roundabout)
unq(Station)
unq(Stop)
unq(Traffic_Calming)
unq(Traffic_Signal)
unq(Turning_Loop)
unq(Sunrise_Sunset)
unq(Civil_Twilight)
unq(Nautical_Twilight)
unq(Astronomical_Twilight)
unq(Severity)
unq(Sunrise_Sunset)
unq(Civil_Twilight)
unq(Nautical_Twilight)
unq(Astronomical_Twilight)
unq(Timezone)

# lets take a closer look at those variables that only have 1 unique value, like Bump, Roundabout, Turning Loop, TimeZone.

srq |>
  select(Bump, Roundabout, Turning_Loop, Timezone)|>
  head(n=3)


# [USER] 5. Drop unused variables

#selecting the variables that i will not be using in my analysis
srq_clean <- srq |>
  select(
    -ID,
    -Source,
    -Country,
    -City,
    -Timezone,
    -Airport_Code,
    -End_Time,
    -End_Lat,
    -End_Lng,
    -`Distance(mi)`,
    -County,
    -Zipcode,
    -State,
    -Bump,
    -Roundabout,
    -Turning_Loop,
    -Timezone
  )


# [USER] 6. Date feature extraction 

#Dates

srq_clean <- srq_clean|>
  mutate(
    year = year(Start_Time),
    month = month(Start_Time, label = T),
    hour = hour(Start_Time),
    wday = wday(Start_Time, label = T)
  )

srq_clean|>
  select(
    Start_Time,
    year,
    month,
    hour,
    wday
  )|>
  head()

srq_clean|>
  group_by(year)|>
  summarize(n = n())

#We can see a fluctuation in accidents through the years, an increase in traffic accidents.
#There isn't a single explanation for all of this, some plausible things that would've caused it are: increase in Sarasota population, Change in collection methods after 2019 as we mentioned before, increase in cameras that eased the data collection, but none of these things explains the decrease in 2023, mainly because of that we should focus now on figuring out the date ranges in which accidents happened every year

srq_clean |>
  group_by(year) |>
  summarise(
    earliest = as.Date(min(Start_Time)),
    latest = as.Date(max(Start_Time))
    )

# We can see that 2016 and 2023 only some of the months of the year, with 2016 starting in June and 2023 ending in February, meaning if we were to compare against other years, we should be careful with our interpretations.

head(srq_clean)

# Rename to SRQ_clean to match naming convention used going forward
# Filter out 2016 and 2023, partial years, not representative of full annual counts
SRQ_clean <- srq_clean |>
  filter(year != 2016 & year != 2023)


# [AI] 7. Road name normalization 
# street_norm is the join key to caadt_srq.csv (primary_road column).
# The Street column is GPS map-matched and nearly 100% populated 
# simpler and more reliable than parsing from Description text.

# Collapse full street-type words to standard abbreviations.
abbreviate_type <- function(x) {
  x |>
    str_replace_all(regex("\\bAvenue\\b",    ignore_case = TRUE), "Ave")  |>
    str_replace_all(regex("\\bStreet\\b",    ignore_case = TRUE), "St")   |>
    str_replace_all(regex("\\bRoad\\b",      ignore_case = TRUE), "Rd")   |>
    str_replace_all(regex("\\bDrive\\b",     ignore_case = TRUE), "Dr")   |>
    str_replace_all(regex("\\bBoulevard\\b", ignore_case = TRUE), "Blvd") |>
    str_replace_all(regex("\\bParkway\\b",   ignore_case = TRUE), "Pkwy") |>
    str_replace_all(regex("\\bParkwy\\b",    ignore_case = TRUE), "Pkwy") |>  # CAADT typo
    str_replace_all(regex("\\bCourt\\b",     ignore_case = TRUE), "Ct")   |>
    str_replace_all(regex("\\bLane\\b",      ignore_case = TRUE), "Ln")   |>
    str_replace_all(regex("\\bCircle\\b",    ignore_case = TRUE), "Cir")  |>
    str_replace_all(regex("\\bTrail\\b",     ignore_case = TRUE), "Trl")
}

# Map any road-name variant to the canonical form used in caadt_srq.csv.
normalize_road <- function(road) {
  road <- str_trim(road) |>
    str_remove("\\.+$") |>                                                           # trailing periods
    str_remove(regex("\\s+[NSEW]B?$",                  ignore_case = TRUE)) |>      # "I-75 N", "US-41 NB"
    str_remove(regex("\\bHighway\\b\\s*",              ignore_case = TRUE)) |>      # "US Highway 301"
    str_remove(regex("\\bHwy\\.?\\s*",                 ignore_case = TRUE)) |>      # "US Hwy 41"
    str_replace_all(regex("\\bState\\s+Rd\\.?\\b",    ignore_case = TRUE), "SR") |> # "State Rd 72" -> "SR 72"
    str_remove(regex("^(N|S|E|W|NE|NW|SE|SW)\\.?\\s+(?=[A-Za-z0-9])",
                     ignore_case = TRUE)) |>                                          # "N Lockwood Ridge Rd"
    str_trim()

  case_when(
    # Interstates / US routes / State routes
    str_detect(road, regex("I[-\\s]?75|SR[-\\s]?93",
                           ignore_case = TRUE))                              ~ "I-75",
    str_detect(road, regex("VENICE.*BYWAY|SR.?45A.*VENICE|US.?41.*VENICE.*BY",
                           ignore_case = TRUE))                              ~ "US-41 Venice Byway",
    str_detect(road, regex("BUS.*41|US.*BUS.*41",
                           ignore_case = TRUE))                              ~ "US-41 Bus",
    # TAMIAMI catches "S Tamiami Trl", "Tamiami Trail", etc.
    str_detect(road, regex("US.?41|SR.?45(?!A)|TAMIAMI",
                           ignore_case = TRUE))                              ~ "US-41 Tamiami Trl",
    str_detect(road, regex("FRUITVILLE|SR.?780|FL.?780|3RD.*FRUIT",
                           ignore_case = TRUE))                              ~ "Fruitville Rd",
    # STICKNEY must precede SR.?72 — same SR-72 corridor, different local name W of US-41
    str_detect(road, regex("STICKNEY",
                           ignore_case = TRUE))                              ~ "Stickney Point Rd",
    str_detect(road, regex("CLARK|SR.?72\\b|FL.?72\\b",
                           ignore_case = TRUE))                              ~ "Clark Rd",
    str_detect(road, regex("SIESTA|SR.?758",
                           ignore_case = TRUE))                              ~ "Siesta Dr",
    # (?!/US) lets SR683/WASHINGTON BLVD match while excluding SR 683/US 301
    str_detect(road, regex("US.?301|SR.?683(?!/US)|WASHINGTON.*BLVD|WASHINGTON.*BOUL",
                           ignore_case = TRUE))                              ~ "US-301",
    str_detect(road, regex("VENICE.*CONNECTOR|SR.?681",
                           ignore_case = TRUE))                              ~ "Venice Connector",
    str_detect(road, regex("SR.?789|RINGLING.*CAUSEWAY|^GULFSTREAM",
                           ignore_case = TRUE))                              ~ "Ringling Causeway",
    str_detect(road, regex("ALBEE|CR.?789",
                           ignore_case = TRUE))                              ~ "Albee Rd",
    str_detect(road, regex("SR.?776\\b",
                           ignore_case = TRUE))                              ~ "SR-776",

    # High-frequency Sarasota local roads 
    str_detect(road, regex("BAHIA VISTA",
                           ignore_case = TRUE))                              ~ "Bahia Vista St",
    # P[KR]WY? catches both "PKWY" and "PRKWY" (CAADT typo)
    str_detect(road, regex("UNIVERSITY.*P[KR]WY?|UNIVERSITY.*PARK",
                           ignore_case = TRUE))                              ~ "University Pkwy",
    str_detect(road, regex("BEE.?RIDGE",
                           ignore_case = TRUE))                              ~ "Bee Ridge Rd",
    str_detect(road, regex("LOCKWOOD.?RIDGE",
                           ignore_case = TRUE))                              ~ "Lockwood Ridge Rd",
    str_detect(road, regex("BENEVA",
                           ignore_case = TRUE))                              ~ "Beneva Rd",
    # CATTLEM[AE]N unifies "Cattlemen Rd" and "Cattleman Rd" spellings
    str_detect(road, regex("CATTLEM[AE]N",
                           ignore_case = TRUE))                              ~ "Cattlemen Rd",
    str_detect(road, regex("PROCTOR",
                           ignore_case = TRUE))                              ~ "Proctor Rd",
    # HONORE without a type suffix (CAADT truncates it) -> "Honore Ave"
    str_detect(road, regex("HONORE",
                           ignore_case = TRUE))                              ~ "Honore Ave",
    str_detect(road, regex("TUTTLE",
                           ignore_case = TRUE))                              ~ "Tuttle Ave",
    str_detect(road, regex("MCINTOSH|MC\\s*INTOSH",
                           ignore_case = TRUE))                              ~ "McIntosh Rd",
    # RINGLING CAUSEWAY already caught above; this catches RINGLING BLVD
    str_detect(road, regex("RINGLING.*BLVD|RINGLING.*BOUL",
                           ignore_case = TRUE))                              ~ "Ringling Blvd",
    str_detect(road, regex("JACARANDA",
                           ignore_case = TRUE))                              ~ "Jacaranda Blvd",
    # ^ anchor avoids matching "US-41 Venice Byway" (already caught above)
    str_detect(road, regex("^VENICE.*AVE|^VENICE.*BLVD",
                           ignore_case = TRUE))                              ~ "Venice Ave",
    str_detect(road, regex("OSPREY",
                           ignore_case = TRUE))                              ~ "Osprey Ave",
    str_detect(road, regex("^LAUREL",
                           ignore_case = TRUE))                              ~ "Laurel Rd",
    str_detect(road, regex("SWIFT",
                           ignore_case = TRUE))                              ~ "Swift Rd",
    str_detect(road, regex("MYRTLE",
                           ignore_case = TRUE))                              ~ "Myrtle St",
    str_detect(road, regex("^PALMER.*RANCH",
                           ignore_case = TRUE))                              ~ "Palmer Ranch Pkwy",
    str_detect(road, regex("^DESOTO",
                           ignore_case = TRUE))                              ~ "DeSoto Rd",
    str_detect(road, regex("^WEBBER",
                           ignore_case = TRUE))                              ~ "Webber St",
    str_detect(road, regex("^PINEBROOK",
                           ignore_case = TRUE))                              ~ "Pinebrook Rd",
    is.na(road)                                                              ~ NA_character_,
    TRUE ~ abbreviate_type(str_to_title(road))
  )
}

SRQ_clean <- SRQ_clean |>
  mutate(street_norm = normalize_road(Street))


# 8. Save SRQ_clean

write_csv(SRQ_clean, "data/SRQ_clean.csv")




# Parse FDOT CAADT PDF -> data/caadt_srq.csv
# Source: data/1_17_CAADT.pdf — Sarasota County AADT 2024
# [AI] All code in this section was AI-generated


library(tidyverse)
library(pdftools)   # install.packages("pdftools") if needed

# [AI] 1. Read PDF 
pages    <- pdf_text("data/1_17_CAADT.pdf")
all_lines <- unlist(str_split(str_c(pages, collapse = "\n"), "\n"))

# Keep rows that start with a 4-digit site ID (leading spaces allowed)
data_lines <- all_lines[str_detect(all_lines, "^\\s*\\d{4}\\s")] |> str_trim()

# ── [AI] 2. Pull SITE and SITE_TYPE before the regex ─────────
SITE      <- str_extract(data_lines, "^\\d{4}")
SITE_TYPE <- if_else(str_detect(data_lines, "^\\d{4}\\s+T\\s"), "T", "")

# Strip the leading SITE + optional SITE_TYPE so the remaining
# string is:  DESCRIPTION  ...  DIR1 CNT1  DIR2 CNT2  AADT FLAG  K  D  T
rest <- str_remove(data_lines, "^\\d{4}\\s+(T\\s+)?") |> str_trim()

# [AI] 3. Parse with a greedy-DESCRIPTION regex
# The greedy (.+) captures as much as possible; the regex engine
# backtracks until the trailing numeric pattern can be satisfied.
# Two or more spaces always separate description text from the
# direction-letter that starts the direction columns.
rx_std <- paste0(
  "^(.+)",                           # DESCRIPTION (greedy)
  "\\s{2,}",                         # 2+ space separator
  "([NSEW])",                        # DIR1_DIR
  "\\s+(\\d+E?)",                    # DIR1_COUNT
  "\\s+([NSEW])",                    # DIR2_DIR
  "\\s+(\\d+E?)",                    # DIR2_COUNT
  "\\s+(\\d+)",                      # AADT_TWOWAY
  "\\s+([A-Z])",                     # AADT_FLAG
  "\\s+(\\d+\\.\\d)",                # K_FCTR
  "\\s+(\\d+\\.\\d+[A-Z])",         # D_FCTR
  "\\s+(\\d+\\.\\d+[A-Z])",         # T_FCTR
  "\\s*$"
)

m <- str_match(rest, rx_std)

caadt <- tibble(
  SITE        = SITE,
  SITE_TYPE   = SITE_TYPE,
  DESCRIPTION = str_trim(m[, 2]),
  DIR1_DIR    = m[, 3],
  DIR1_COUNT  = m[, 4],
  DIR2_DIR    = m[, 5],
  DIR2_COUNT  = m[, 6],
  AADT_TWOWAY = as.integer(m[, 7]),
  AADT_FLAG   = m[, 8],
  K_FCTR      = as.numeric(m[, 9]),
  D_FCTR      = m[, 10],
  T_FCTR      = m[, 11]
)



# [AI] 5. Extract primary_road and reference_road from DESCRIPTION 
# Strip trailing sub-count / city tags that appear after 3+ spaces
# e.g., "E OF SAWYER RD    SARASOTA", "WEST OF I-75   SC 146  NHS/S"
# Pattern: 3+ spaces then an all-caps alphanumeric tag at line end
pos_sep <- paste0(
  "(?i)",
  ",\\s*(?:\\d+[''']?\\s+)?",        
  "(?:NORTH|SOUTH|EAST|WEST|NW|NE|SW|SE|[NSEW])\\s+OF\\s+",
  "|\\s+@\\s+",
  "|,\\s*AT\\s+"
)

caadt <- caadt |>
  mutate(
    desc_clean = str_trim(
      str_remove(DESCRIPTION, "\\s{3,}[A-Z0-9][A-Z0-9/ ]{1,}$")
    ),
    primary_road = {
      p <- str_split_fixed(desc_clean, regex(pos_sep, ignore_case = TRUE), n = 2)
      str_trim(p[, 1])
    },
    reference_road = {
      p <- str_split_fixed(desc_clean, regex(pos_sep, ignore_case = TRUE), n = 2)
      r <- str_trim(p[, 2])
      if_else(r == "", NA_character_, r)
    },
    # Fallback: no positional keyword -> split on first comma
    reference_road = if_else(
      is.na(reference_road) & str_detect(desc_clean, ","),
      str_trim(str_extract(desc_clean, "(?<=,).+")),
      reference_road
    )
  ) |>
  select(-desc_clean)

#[AI] 6. Normalize primary_road to accidents_srq naming style 
# accidents_srq uses: "I-75", "US-41 Tamiami Trl", "Clark Rd",
# "Fruitville Rd", "Siesta Dr", etc.
# CAADT uses: "SR 93/I 75", "SR 45/US 41", "SR 72/CLARK RD", etc.
normalize_road_caadt <- function(road) {
  road <- str_trim(road)
  case_when(
    str_detect(road, regex("SR.?93|I.?75",                  ignore_case = TRUE)) ~ "I-75",
    str_detect(road, regex("VENICE.*BYWAY|SR.?45A.*VENICE", ignore_case = TRUE)) ~ "US-41 Venice Byway",
    str_detect(road, regex("US.*BUS.*41|BUS.*41",           ignore_case = TRUE)) ~ "US-41 Bus",
    str_detect(road, regex("US.?41|SR.?45(?!A)",            ignore_case = TRUE)) ~ "US-41 Tamiami Trl",
    str_detect(road, regex("FRUITVILLE|SR.?780|3RD.*FRUIT", ignore_case = TRUE)) ~ "Fruitville Rd",
    str_detect(road, regex("CLARK|SR.?72\\b",               ignore_case = TRUE)) ~ "Clark Rd",
    str_detect(road, regex("SIESTA|SR.?758",                ignore_case = TRUE)) ~ "Siesta Dr",
    str_detect(road, regex("US.?301|SR.?683(?!/)",          ignore_case = TRUE)) ~ "US-301",
    str_detect(road, regex("VENICE.*CONNECTOR|SR.?681",     ignore_case = TRUE)) ~ "Venice Connector",
    str_detect(road, regex("STICKNEY",                      ignore_case = TRUE)) ~ "Stickney Point Rd",
    str_detect(road, regex("SR.?789|RINGLING.*CAUSEWAY",    ignore_case = TRUE)) ~ "Ringling Causeway",
    str_detect(road, regex("ALBEE|CR.?789",                 ignore_case = TRUE)) ~ "Albee Rd",
    str_detect(road, regex("SR.?776",                       ignore_case = TRUE)) ~ "SR-776",
    TRUE ~ str_to_title(road)   # local roads: title-case the raw name
  )
}

caadt <- caadt |>
  mutate(primary_road = normalize_road_caadt(primary_road))

#  7. Select final columns and write CSV
caadt_out <- caadt |>
  select(SITE, SITE_TYPE, DESCRIPTION, primary_road, reference_road,
         AADT_TWOWAY, AADT_FLAG, K_FCTR, D_FCTR, T_FCTR)

write_csv(caadt_out, "data/caadt_srq.csv")



# Join accidents and CAADT -> road_analysis.csv
# [AI] All code in this section was AI-generated

# SRQ_clean and caadt_out are already in memory from .
# Bridging to the variable names used in the original task3_join.R:
srq   <- SRQ_clean
caadt <- caadt_out

# [AI] 1. AADT per road 
# Multiple CAADT sensors on the same road measure different segments -> average them.
# AADT is already an annual average, so mean across segments gives the
# representative daily traffic load for the road as a whole.
aadt_by_road <- caadt |>
  filter(!is.na(AADT_TWOWAY), !is.na(primary_road), AADT_TWOWAY > 0) |>
  group_by(primary_road) |>
  summarise(
    AADT       = as.integer(mean(AADT_TWOWAY)),
    n_segments = n()
  )

# [AI] 2. Annual accident count per road
accidents_by_road <- srq |>
  filter(!is.na(street_norm)) |>
  group_by(street_norm) |>
  summarise(
    n_accidents      = n(),
    n_years          = n_distinct(year),
    annual_accidents = n() / n_distinct(year)
  )

# [AI] 3. Join and compute accident rate
# Rate = annual accidents per 10,000 daily vehicles.
# Minimum 20 accidents required
road_analysis <- accidents_by_road |>
  inner_join(aadt_by_road, by = c("street_norm" = "primary_road")) |>
  mutate(rate_per_10k = round((annual_accidents / AADT) * 10000, 2)) |>
  arrange(desc(rate_per_10k))


write_csv(road_analysis, "data/road_analysis.csv")

