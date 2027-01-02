regional_data <- "External Data/regional.xlsx"

#Function to read external regional dataset
read_regional <- function(sheet, value_name) {
  read_excel(regional_data, sheet = sheet) %>%
    pivot_longer(cols = -year, names_to = "region", values_to = value_name)
}

runemp_raw  <- read_regional("unemp",       "runemp_raw")
runemp_devi <- read_regional("unemp_devi",  "runemp_devi")
rearn_raw   <- read_regional("earn",        "rearn_raw")
rearn_devi  <- read_regional("earn_devi",   "rearn_devi")
rhome_bachfee <- read_regional("home_bachfee", "rhome_bachfee")
runicount   <- read_regional("uniperpop",   "runicount")
rKaitz      <- read_regional("rKaitz",      "rKaitz")
runemp_avg <- read_excel("External Data/regional.xlsx", sheet = "unemp_avg")
rearn_avg  <- read_excel("External Data/regional.xlsx", sheet = "earn_avg")
CPI        <- read_excel("External Data/regional.xlsx", sheet = "CPI")%>%
  dplyr::select(year, CPI) 

## Function to add macro regional variable at age X into the dataset
add_variable_at_age <- function(data, lookup, year = "year", region = "region", new_name) {
  new_col <- rlang::as_name(rlang::enquo(new_name))
  lookup_keys <- intersect(c("year", "region"), names(lookup))
  value_col   <- setdiff(names(lookup), lookup_keys)
  
  # Data-side column for each lookup key, e.g. year -> "year16"
  data_cols <- c(
    year   = rlang::as_name(rlang::enquo(year)),
    region = rlang::as_name(rlang::enquo(region))
  )
  
  # Names = columns in data (left), values = columns in lookup (right)
  by <- setNames(lookup_keys, data_cols[lookup_keys])
  
  lookup %>%
    dplyr::select(dplyr::all_of(c(lookup_keys, value_col))) %>%
    dplyr::rename(!!new_col := dplyr::all_of(value_col)) %>%
    dplyr::left_join(data, ., by = by)
}

usoc_temp <- usoc_clean %>%
  add_variable_at_age(runemp_raw,  year16, region16, runemp16_raw) %>%
  add_variable_at_age(runemp_raw,  year18, region18, runemp18_raw) %>%
  add_variable_at_age(runemp_raw,  year22, region22, runemp22_raw) %>%
  add_variable_at_age(rearn_raw,   year16, region16, rearn16_raw) %>%
  add_variable_at_age(rearn_raw,   year18, region18, rearn18_raw) %>%
  add_variable_at_age(rearn_raw,   year22, region22, rearn22_raw) %>%
  add_variable_at_age(runemp_devi, year16, region16, runemp16_devi) %>%
  add_variable_at_age(runemp_devi, year18, region18, runemp18_devi) %>%
  add_variable_at_age(runemp_devi, year22, region22, runemp22_devi) %>%
  add_variable_at_age(rearn_devi,  year16, region16, rearn16_devi) %>%
  add_variable_at_age(rearn_devi,  year18, region18, rearn18_devi) %>%
  add_variable_at_age(rearn_devi,  year22, region22, rearn22_devi) %>%
  add_variable_at_age(runemp_avg,  region = region16, new_name = runemp16_avg) %>%
  add_variable_at_age(rearn_avg,   region = region16, new_name = rearn16_avg) %>%
  add_variable_at_age(runemp_raw,  new_name = runemp_current) %>%
  add_variable_at_age(rearn_raw,   new_name = rearn_current) %>%
  add_variable_at_age(runicount,   year16, region16, runicount16) %>%
  add_variable_at_age(rhome_bachfee, year16, region16, home_bachfee)%>%
  add_variable_at_age(CPI,    year18, new_name = CPI18) %>%
  add_variable_at_age(CPI,    new_name = CPI) %>%
  add_variable_at_age(rKaitz, new_name = rKaitz)

## Real minimum wage and CPI
mw_cpi <- read_excel("External Data/mw_cpi.xlsx", sheet = "real_converted")

get_real_mw <- function(year, age) {
  if (is.na(year) || is.na(age)) return(NA)
  if (!(year %in% mw_cpi$year)) return(NA)
  
  row <- mw_cpi[mw_cpi$year == year, ]
  
  col <- if (age < 18) {
    "Under 18"
  } else if (age >= 25) {
    "25 and over"
  } else {
    as.character(age)
  }
  
  val <- row[[col]]
  if (is.na(val)) return(NA)
  return(val)
}

# Apply to usoc_clean
usoc_temp$realMW <- mapply(get_real_mw, usoc_temp$year, usoc_temp$age)
usoc_temp$Kaitz <- mw_cpi$Kaitz[match(usoc_temp$year, mw_cpi$year)]

# FINAL DATASET
usoc_full <- usoc_temp %>%
  ungroup() %>%
  arrange(pidp, year) %>%
  group_by(pidp) %>%
  mutate(
    lwage = log(fimnlabgrs_dv/CPI*100),
    hbachfee18_real = (home_bachfee/CPI18*100),
    OtherDip_exclude = ifelse(hiqual == "OtherDip", 1, 0),
    OtherQual_exclude = ifelse(hiqual == "OtherQual", 1, 0)
  )%>%
  dplyr::select(pidp, year, age, birth_year, region, region16, region18, region22,
                year16, year18, year22, runicount16, runemp16_raw, runemp18_raw, 
                runemp22_raw, runemp16_devi, runemp18_devi, runemp22_devi, 
                runemp_current, rearn16_raw, rearn18_raw, rearn22_raw, 
                rearn16_devi, rearn18_devi, rearn22_devi, 
                rearn_current, runemp16_avg, rearn16_avg, rKaitz, lwage, 
                hiqual, GCSE, ALevel, VOC, Bachelor, HigherDeg, OtherDip_exclude, expyrs, 
                expyrs2, Kaitz, ability, hbachfee18_real, numSib, 
                PGLoan2016, race, sex, momeduc, isWorkingFT) %>%
  
  #Filter out Chanel Islands because too few obs, and experience count only work reliably i
  filter(!region %in% c("channel.islands"), min(age) <= 22) %>%
  
  #Have to put the mutate here because left_join in add_variable_at_age forces region to be character
  mutate(
    region = factor(region, levels = c(
      "london", "east", "east.midlands", "north.east", "north.west", 
      "south.east", "south.west", "west.midlands","yorkshire.and.the.humber",
      "scotland", "northern.ireland", "wales")),
    region16 = factor(region16, levels = c(
      "london", "east", "east.midlands", "north.east", "north.west", 
      "south.east", "south.west", "west.midlands","yorkshire.and.the.humber",
      "scotland", "northern.ireland", "wales")),
    hiqual = factor(hiqual,
                    levels = c("Noqual", "GCSE", "ALevel", "Vocational", 
                               "OtherQual", "OtherDip", "Bachelor", "HigherDeg"))
  )%>%
  ungroup()

## MAKING THE COMPLETE SAMPLE (eliminate all obs with N/A data in one necessary column)
vars <- c("lwage", "sex", "race", "numSib", "runemp_current", "rearn_current",
          "hiqual", "expyrs", "runemp16_devi", "runemp18_devi", "runemp22_devi", 
          "rearn16_devi", "rearn18_devi", "rearn22_devi", "hbachfee18_real", 
          "runicount16", "PGLoan2016", "pidp")

usoc_complete <- usoc_full[complete.cases(usoc_full[, vars]), ]  %>% 
  filter(!hiqual %in% c("OtherQual"))

usoc_complete %>%
  group_by(hiqual) %>%
  summarise(
    n = n(),
    mean_lw = mean(lwage, na.rm = TRUE),
    median_lw = median(lwage, na.rm = TRUE),
    sd_lw = sd(lwage, na.rm = TRUE)
  ) %>%
  mutate(across(mean_lw:sd_lw, ~round(.x, 5)))
