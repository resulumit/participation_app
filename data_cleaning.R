# load the required libraries ---------------------------------------------

library(rio)
library(tidyverse)
library(survey)
library(countrycode)
library(viridis)

# import datasets ---------------------------------------------------------

# Define the desired variable names and descriptions
desired_vars <- c(
        essround = "ess round",
        cntry = "country",
        pspwght = "Post-stratification weight including design weight [for country-based analysis]",
        pweight = "Population size weight (must be combined with dweight or pspwght) [to combine data from multiple countries]",
        gndr = "Gender", 
        agea = "Age",
        electorate = "Electorate",
        hinctnta = "Household income",
        eisced = "Education", 
        domicil = "Domicile",
        ctzcntr = "Citizen of country",
        brncntr = "Born in country",
        rlgblg  = "Belonging to particular religion or denomination",
        dscrgrp = "Member of a group discriminated against in this country",
        uemp12m = "Any period of unemployment and work seeking lasted 12 months or more",
        mbtru  = "Member of trade union or similar organisation",
        vote = "Voted in the last national election",
        contplt = "Contacted a politician",
        badge = "Displayed a campaign sticker",
        sgnptit = "Signed a petition",
        donprty = "Donated to a party",
        pbldmn = "Taken part in lawful public demonstration",
        ilglpst = "Participated illegal protest activities",
        pbldmna = "Attended a demonstration",
        pstplonl = "Posted about politics online",
        bctprd = "Boycotted a product",
        bghtprd = "Bought a product",
        wrkprty = "Worked in political party or action group",
        wrkorg = "Worked in another organisation or association",
        volunfp = "Volunteered for an organisation"
)

# List of actual variable names (i.e., the names of the elements in the desired_vars list)
actual_variable_names <- names(desired_vars)

# Function to load specific variables from a .dta file
load_selected_vars <- function(file, vars) {
        data <- import(file)
        existing_vars <- intersect(names(data), vars)
        
        # Subset the data based on the existing variables
        sub_data <- data[, existing_vars, drop = FALSE]
        
        # Add the missing columns with NA values
        missing_vars <- setdiff(vars, existing_vars)
        for (var in missing_vars) {
                sub_data[[var]] <- NA
        }
        
        # Return the data with the same structure
        return(sub_data[, vars, drop = FALSE])
}


# Specify the folder path
folder_path <- "_data_raw/ess"

# List all ".dta" files in the folder
dta_files <- list.files(folder_path, pattern = "\\.dta$", full.names = TRUE)

# Load and bind data from all files
all_data <- lapply(dta_files, load_selected_vars, vars = actual_variable_names)


# Combine the data into a single dataframe
combined_data <- do.call(rbind, all_data) |>
        mutate(year = case_when(essround == 11 ~ 2023,
                                essround == 10 ~ 2020,
                                essround == 9 ~ 2018,
                                essround == 8 ~ 2016,
                                essround == 7 ~ 2014,
                                essround == 6 ~ 2012,
                                essround == 5 ~ 2010,
                                essround == 4 ~ 2008,
                                essround == 3 ~ 2006,
                                essround == 2 ~ 2004,
                                essround == 1 ~ 2002
                                ))

df <- combined_data |>
        mutate(
                country = countrycode(cntry, origin = "iso2c", destination = "country.name"),
                country = if_else(cntry == "XK", "Kosovo", country),
                region = ifelse(
                        country %in% c(
                                "Belgium",
                                "France",
                                "Netherlands",
                                "Ireland",
                                "United Kingdom",
                                "Luxembourg",
                                "Switzerland",
                                "Austria",
                                "Germany"
                        ),
                        "Western Europe",
                        ifelse(
                                country %in% c(
                                        "Bulgaria",
                                        "Czechia",
                                        "Estonia",
                                        "Croatia",
                                        "Hungary",
                                        "Lithuania",
                                        "Poland",
                                        "Slovenia",
                                        "Slovakia",
                                        "Latvia",
                                        "Romania",
                                        "Montenegro",
                                        "North Macedonia",
                                        "Albania",
                                        "Kosovo",
                                        "Serbia",
                                        "Russia",
                                        "Ukraine"
                                ),
                                "Central and Eastern Europe",
                                ifelse(
                                        country %in% c("Greece", "Italy", "Spain", "Portugal", "Cyprus", "Turkey"),
                                        "Southern Europe",
                                        ifelse(
                                                country %in% c("Iceland", "Norway", "Denmark", "Sweden", "Finland"),
                                                "Northern Europe",
                                                "Other"
                                        )
                                )
                        )
                )
        ) |>
        filter(country != "Israel") |>
        mutate(voted = case_when(vote == 2 ~ 0,
                                 vote == 3 ~ NA_real_,
                                 TRUE ~ vote),
               uni = case_when(eisced %in% c(6, 7) ~ "Yes",
                               eisced %in% c(0, 1, 2, 3, 4, 5) ~ "No",
                               TRUE ~ NA_character_),
               electorate = case_when(vote == 1 ~ "Voted",
                                      vote == 2 ~ "Didn't\nVote",
                                      vote == 3 ~ "Not\nEligible"),
               gender = case_when(gndr == 1 ~ "Male",
                                  gndr == 2 ~ "Female"),
               agea = case_when(agea < 48 ~ "Below\nMedian", 
                                agea >= 48 ~ "At or Above\nMedian"),
               hinctnta = case_when(hinctnta < 5 ~ "Below\nMedian", 
                                    hinctnta >= 5 ~ "At or Above\nMedian"),
               ctzcntr = case_when(ctzcntr == 1 ~ "Yes",
                                   ctzcntr == 2 ~ "No"),
               brncntr = case_when(brncntr == 1 ~ "Yes",
                                   brncntr == 2 ~ "No"),
               rlgblg = case_when(rlgblg == 1 ~ "Yes",
                                  rlgblg == 2 ~ "No"),
               dscrgrp = case_when(dscrgrp == 1 ~ "Yes",
                                   dscrgrp == 2 ~ "No"),
               uemp12m = case_when(uemp12m == 1 ~ "Yes",
                                   uemp12m == 2 ~ "No"),
               mbtru  = case_when(mbtru == 1 ~ "Yes",
                                  mbtru == 2 ~ "Yes",
                                  mbtru == 3 ~ "No"),
               contplt = case_when(contplt == 2 ~ 0,
                                   TRUE ~ contplt),
               donprty = case_when(donprty == 2 ~ 0,
                                   TRUE ~ donprty),
               badge = case_when(badge == 2 ~ 0,
                                 TRUE ~ badge),
               sgnptit = case_when(sgnptit == 2 ~ 0,
                                   TRUE ~ sgnptit),
               pbldmn = case_when(pbldmn == 2 ~ 0,
                                  TRUE ~ pbldmn),
               pbldmna = case_when(pbldmna == 2 ~ 0,
                                   TRUE ~ pbldmna),
               demo = if_else(year < 2020, pbldmn, pbldmna),
               bctprd = case_when(bctprd == 2 ~ 0,
                                  TRUE ~ bctprd),
               pstplonl = case_when(pstplonl == 2 ~ 0,
                                    TRUE ~ pstplonl),
               ilglpst = case_when(ilglpst == 2 ~ 0,
                                   TRUE ~ ilglpst),
               volunfp = case_when(volunfp == 2 ~ 0,
                                   TRUE ~ volunfp),
               bghtprd = case_when(bghtprd == 2 ~ 0,
                                   TRUE ~ bghtprd),
               wrkprty = case_when(wrkprty == 2 ~ 0,
                                   TRUE ~ wrkprty),
               wrkorg = case_when(wrkorg == 2 ~ 0,
                                  TRUE ~ wrkorg)
               )|>
        select(-essround, -cntry, -vote, -gndr, -pbldmn, -pbldmna, -eisced) |>
        group_by(region, country, year, pweight) |>
        mutate(
                across(where(is.numeric), ~ if(n_distinct(.) == 1) rep(NA_real_, length(.)) else .),
                across(where(is.character), ~ if(n_distinct(.) == 1) rep(NA_character_, length(.)) else .)
        ) |>
        ungroup()
        
export(df, "ess.Rdata")

##########################################################################
# idea_turnout
########################################################################## 

years_ess <- unique(sort(df$year))
countries_ess <- unique(sort(df$country))
country_region_ess <- df |>
        select(country, region) |>
        distinct()

df_idea <- import("_data_raw/idea_export_voter_turnout_database_region.xlsx") |>
        mutate(country = countrycode(ISO2, origin = "iso2c", destination = "country.name")) |>
        select(country, year = Year, election_type = "Election Type",
               turnout = "Voter Turnout", population = "Voting age population") |>
        mutate(turnout = parse_number(turnout) / 100,
               election_type = tolower(election_type),
               population = as.numeric(gsub(",", "", population))) |>
        mutate(year = as.numeric(substr(year, start = 1, stop = 4))) |>
        filter(between(year, min(years_ess) - 5, max(years_ess)),
               country %in% countries_ess) |>
        group_by(country, year, election_type) |>
        summarise(turnout = mean(turnout, na.rm = TRUE),
                  population = mean(population, na.rm = TRUE)) |>
        group_by(country, year) |>
        mutate(population = mean(population, na.rm = TRUE)) |>
        ungroup() |>
        pivot_wider(id_cols = c("country", "year", "population"), 
                    names_from = "election_type", values_from = "turnout") |>
        rename(voted_par = "parliamentary", voted_pre = "presidential",
               voted_ep = "eu parliament")

# Create a data frame with all combinations of 'country' and 'year'
df_idea_expanded <- expand.grid(country = countries_ess, year = (min(years_ess) - 5):max(years_ess)) |>
        left_join(df_idea, by = c("country", "year")) |>
        group_by(country) |>
        arrange(year) |>
        fill(population, voted_par, voted_pre, voted_ep) |>
        ungroup() |>
        filter(year %in% years_ess)

idea_europe <- df_idea_expanded |>
        group_by(year) |>
        summarize(
                across(
                        .cols = c(voted_par, voted_pre, voted_ep),
                        .fns = ~ifelse(
                                sum(!is.na(.)) == 0, NA_real_, 
                                sum(.[!is.na(.)] * population[!is.na(.)], na.rm = TRUE) / 
                                        sum(population[!is.na(.)], na.rm = TRUE)
                        ),
                        .names = "weighted_avg_{.col}"
                ),
                .groups = "drop"
        ) |>
        mutate(level = "europe", region = NA_character_, country = NA_character_) |>
        select(level, region, country, year, voted_par = "weighted_avg_voted_par",
               voted_pre = "weighted_avg_voted_pre",
               voted_ep = "weighted_avg_voted_ep")

idea_region <- df_idea_expanded |>
        left_join(country_region_ess, by = "country") |>
        group_by(region, year) |>
        summarize(
                across(
                        .cols = c(voted_par, voted_pre, voted_ep),
                        .fns = ~ifelse(
                                sum(!is.na(.)) == 0, NA_real_, 
                                sum(.[!is.na(.)] * population[!is.na(.)], na.rm = TRUE) / 
                                        sum(population[!is.na(.)], na.rm = TRUE)
                        ),
                        .names = "weighted_avg_{.col}"
                ),
                .groups = "drop"
        )  |>
        mutate(level = "region", country = NA_character_) |>
        select(level, region, country, year, voted_par = "weighted_avg_voted_par",
               voted_pre = "weighted_avg_voted_pre",
               voted_ep = "weighted_avg_voted_ep")

idea_combined <- df_idea_expanded |>
        mutate(level = "country", region = NA_character_) |>
        select(level, region, country, year, voted_par,
               voted_pre,
               voted_ep) |>
        rbind(idea_europe, idea_region) 

##########################################################################
# longitudinal analysis: europe
##########################################################################        

europe_datasets <- list()

variables_outcome <- c("contplt",
                       "badge",
                       "demo",
                       "sgnptit",
                       "donprty",
                       "ilglpst",
                       "pstplonl",
                       "bghtprd",
                       "wrkprty",
                       "wrkorg",
                       "volunfp",
                       "voted", 
                       "bctprd")

for (a in 1:length(years_ess)) {
        for (b in 1:length(variables_outcome)) {
                
                # prepare the dataset
                df1 <- df |>
                        filter(year == years_ess[a]) |>
                        select( variables_outcome[b],
                                pspwght,
                                pweight
                        )
                
                # Check if df1 has exactly four columns and none of them are all NA.
                if (ncol(df1) == 3 &&
                    !any(sapply(df1, function(x)
                            all(is.na(
                                    x
                            ))))) {
                        # the design
                        desing_europe <-
                                svydesign(
                                        ids = ~ 1,
                                        data = df1,
                                        weights = ~ pspwght * pweight
                                )
                        
                        # the means
                        means_europe <- svymean(
                                x = as.formula(
                                        paste(
                                                "~",
                                                variables_outcome[b]
                                        )
                                ),
                                na.rm = TRUE,
                                design = desing_europe
                        ) 
                        
                        
                        # Convert the mean result to a data frame or tibble
                        means_europe <- as.data.frame(means_europe) |>
                                mutate(year = years_ess[a]) |>
                                select(year, mean) |>
                                rename(!!variables_outcome[b] := mean)
                                
                        # Store the resulting datasets in the list
                        europe_datasets[[paste(
                                "means_europe_",
                                a,
                                "_",
                                b,
                                sep = ""
                        )]] <- means_europe
                        
                } else {
                        # Skip to the next iteration if the condition is not met.
                        next
                }
                
        }
}


df_europe <- bind_rows(europe_datasets) |>
        select(year, voted, contplt, 
               badge, demo, bghtprd, sgnptit, bctprd, donprty, pstplonl, volunfp,
               ilglpst, wrkprty, wrkorg) |>
        group_by(year) |>
        summarise(across(voted:wrkorg, ~ if(all(is.na(.))) NA else max(., na.rm = TRUE), .names = "max_{.col}")) |>
        rename_with(~ gsub("^max_", "", .), starts_with("max_")) |>
        ungroup() |>
        mutate(level = "europe", region = NA_character_, country = NA_character_, 
               subgroup = NA_character_, subgroup_value = NA_character_) |>
        select(level, region, country, year, subgroup, subgroup_value, voted, contplt, 
               badge, demo, bghtprd, sgnptit, bctprd, donprty, pstplonl, volunfp,
               ilglpst, wrkprty, wrkorg)
        
        
##########################################################################
# longitudinal analysis:  regions
##########################################################################        

region_datasets <- list()

regions_ess <- unique(sort(df$region))

for (a in 1:length(years_ess)) {
        for (b in 1:length(variables_outcome)) {
                
                # prepare the dataset
                df1 <- df |>
                        filter(year == years_ess[a]) |>
                        select( region,
                                variables_outcome[b],
                                pspwght,
                                pweight
                        )
                
                # Check if df1 has exactly four columns and none of them are all NA.
                if (ncol(df1) == 4 &&
                    !any(sapply(df1, function(x)
                            all(is.na(
                                    x
                            ))))) {
                        # the design
                        desing_region <-
                                svydesign(
                                        ids = ~ 1,
                                        data = df1,
                                        weights = ~ pspwght * pweight
                                )
                        
                        # the means
                        means_region <- svyby(
                                formula = as.formula(
                                        paste(
                                                "~",
                                                variables_outcome[b]
                                        )
                                ),
                                na.rm = TRUE,
                                by = ~region,
                                design = desing_region,
                                FUN = svymean
                        ) |>
                                mutate(
                                        year = years_ess[a]
                                )
                        
                        
                        # Store the resulting datasets in the list
                        region_datasets[[paste(
                                "means_region_",
                                a,
                                "_",
                                b,
                                sep = ""
                        )]] <- means_region
                        
                } else {
                        # Skip to the next iteration if the condition is not met.
                        next
                }
                
        }
}


df_region <- bind_rows(region_datasets) |>
        filter(!is.na(year)) |>
        select(region, year, voted, contplt, 
               badge, demo, bghtprd, sgnptit, bctprd, donprty, pstplonl, volunfp,
               ilglpst, wrkprty, wrkorg) |>
        group_by(region, year) |>
        summarise(across(voted:wrkorg, ~ if(all(is.na(.))) NA else max(., na.rm = TRUE), .names = "max_{.col}")) |>
        rename_with(~ gsub("^max_", "", .), starts_with("max_")) |>
        ungroup()|>
        mutate(level = "region", country = NA_character_, 
               subgroup = NA_character_, subgroup_value = NA_character_) |>
        select(level, region, country, year, subgroup, subgroup_value, voted, contplt, 
               badge, demo, bghtprd, sgnptit, bctprd, donprty, pstplonl, volunfp,
               ilglpst, wrkprty, wrkorg)


##########################################################################
# longitudinal analysis:  countries
##########################################################################        
        
country_datasets <- list()

for (a in 1:length(years_ess)) {
        for (b in 1:length(variables_outcome)) {
                                
                                # prepare the dataset
                                df1 <- df |>
                                        filter(year == years_ess[a]) |>
                                        select( country,
                                                variables_outcome[b],
                                                pspwght
                                        )
                                
                                # Check if df1 has exactly four columns and none of them are all NA.
                                if (ncol(df1) == 3 &&
                                    !any(sapply(df1, function(x)
                                            all(is.na(
                                                    x
                                            ))))) {
                                        # the design
                                        desing_country <-
                                                svydesign(
                                                        ids = ~ 1,
                                                        data = df1,
                                                        weights = ~ pspwght
                                                )
                                        
                                        # the means
                                        means_country <- svyby(
                                                formula = as.formula(
                                                        paste(
                                                                "~",
                                                                variables_outcome[b]
                                                        )
                                                ),
                                                na.rm = TRUE,
                                                by = ~country,
                                                design = desing_country,
                                                FUN = svymean
                                        ) |>
                                                mutate(
                                                        year = years_ess[a]
                                                )
                                        
                                        
                                        # Store the resulting datasets in the list
                                        country_datasets[[paste(
                                                "means_country_",
                                                a,
                                                "_",
                                                b,
                                                sep = ""
                                        )]] <- means_country
                                        
                                } else {
                                        # Skip to the next iteration if the condition is not met.
                                        next
                                }
                                
                }
}


df_country <- bind_rows(country_datasets) |>
        filter(!is.na(year)) |>
        select(country, year, voted, contplt, 
               badge, demo, bghtprd, sgnptit, bctprd, donprty, pstplonl, volunfp,
               ilglpst, wrkprty, wrkorg) |>
        group_by(country, year) |>
        summarise(across(voted:wrkorg, ~ if(all(is.na(.))) NA else max(., na.rm = TRUE), .names = "max_{.col}")) |>
        rename_with(~ gsub("^max_", "", .), starts_with("max_")) |>
        ungroup() |>
        mutate(level = "country", region = NA_character_, 
               subgroup = NA_character_, subgroup_value = NA_character_) |>
        select(level, region, country, year, subgroup, subgroup_value,voted, contplt, 
               badge, demo, bghtprd, sgnptit, bctprd, donprty, pstplonl, volunfp,
               ilglpst, wrkprty, wrkorg)
        

##########################################################################
# subgroup analysis: europe
##########################################################################   

subgroup_europe <- list()

variables_subgroup <- c("uni", "gender", "agea", "electorate", "hinctnta",  "ctzcntr", "brncntr", 
                        "rlgblg", "dscrgrp", "uemp12m", "mbtru")

for (b in 1:length(years_ess)) {
        for (c in 1:length(variables_outcome)) {
                for (d in 1:length(variables_subgroup)) {
                                
                                # prepare the dataset
                                df1 <- df |>
                                        filter(year == years_ess[b]) |>
                                        select(
                                                variables_outcome[c],
                                                variables_subgroup[d],
                                                pspwght,
                                                pweight
                                        )
                                
                                # Check if df1 has exactly four columns and none of them are all NA.
                                if (ncol(df1) == 4 &&
                                    !any(sapply(df1, function(x)
                                            all(is.na(
                                                    x
                                            ))))) {
                                        # the design
                                        desing_europe <-
                                                svydesign(
                                                        ids = ~ 1,
                                                        data = df1,
                                                        weights = ~ pspwght * pweight
                                                )
                                        
                                        # the means
                                        means_europe <- svyby(
                                                formula = as.formula(
                                                        paste(
                                                                "~",
                                                                variables_outcome[c]
                                                        )
                                                ),
                                                na.rm = TRUE,
                                                by = as.formula(
                                                        paste(
                                                                "~ ",
                                                                variables_subgroup[d]
                                                        )
                                                ),
                                                design = desing_europe,
                                                FUN = svymean
                                        ) |>
                                                mutate(
                                                        level = "europe",
                                                        year = years_ess[b],
                                                        subgroup = variables_subgroup[d],
                                                )
                                        
                                        
                                        # Store the resulting datasets in the list
                                        subgroup_europe[[paste(
                                                "means_europe_",
                                                b,
                                                "_",
                                                c,
                                                "_",
                                                d,
                                                sep = ""
                                        )]] <- means_europe
                                        
                                } else {
                                        # Skip to the next iteration if the condition is not met.
                                        next
                                }
                                
                        }
                }
        }

df_europe_subgroup <- bind_rows(subgroup_europe) |>
        mutate(subgroup_value = case_when(subgroup == "uni" ~ uni,
                                          subgroup == "gender" ~ gender,
                                          subgroup == "agea" ~ agea,
                                          subgroup == "electorate" ~ electorate,
                                          subgroup == "hinctnta" ~ hinctnta,
                                          subgroup ==  "ctzcntr" ~ ctzcntr,
                                          subgroup == "brncntr" ~ brncntr,
                                          subgroup == "rlgblg" ~ rlgblg,
                                          subgroup == "dscrgrp" ~ dscrgrp,
                                          subgroup == "uemp12m" ~ uemp12m,
                                          subgroup == "mbtru" ~ mbtru)) |>
        mutate(country = NA_character_, region = NA_character_) |>
        select(level, region, country, year, subgroup, subgroup_value, voted, contplt, 
               badge, demo, bghtprd, sgnptit, bctprd, donprty, pstplonl, volunfp,
               ilglpst, wrkprty, wrkorg) |>
        group_by(level, region, country, year, subgroup, subgroup_value) |>
        summarise(across(voted:wrkorg, ~ if(all(is.na(.))) NA else max(., na.rm = TRUE), .names = "max_{.col}")) |>
        rename_with(~ gsub("^max_", "", .), starts_with("max_"))

##########################################################################
# subgroup analysis: region
##########################################################################   

subgroup_region <- list()

for (a in 1:length(regions_ess)) {
        for (b in 1:length(years_ess)) {
                for (c in 1:length(variables_outcome)) {
                        for (d in 1:length(variables_subgroup)) {
                                
                                # prepare the dataset
                                df1 <- df |>
                                        filter(region == regions_ess[a]) |>
                                        filter(year == years_ess[b]) |>
                                        select(
                                                variables_outcome[c],
                                                variables_subgroup[d],
                                                pspwght,
                                                pweight
                                        )
                                
                                # Check if df1 has exactly four columns and none of them are all NA.
                                if (ncol(df1) == 4 &&
                                    !any(sapply(df1, function(x)
                                            all(is.na(
                                                    x
                                            ))))) {
                                        desing_region <-
                                                svydesign(
                                                        ids = ~ 1,
                                                        data = df1,
                                                        weights = ~ pspwght * pweight
                                                )
                                        
                                        # the means
                                        means_region <- svyby(
                                                formula = as.formula(
                                                        paste(
                                                                "~",
                                                                variables_outcome[c]
                                                        )
                                                ),
                                                na.rm = TRUE,
                                                by = as.formula(
                                                        paste(
                                                                "~ ",
                                                                variables_subgroup[d]
                                                        )
                                                ),
                                                design = desing_region,
                                                FUN = svymean
                                        ) |>
                                                mutate(
                                                        level = "region",
                                                        region = regions_ess[a],
                                                        year = years_ess[b],
                                                        subgroup = variables_subgroup[d],
                                                )
                                        
                                        
                                        # Store the resulting datasets in the list
                                        subgroup_region[[paste(
                                                "means_region_",
                                                a,
                                                "_",
                                                b,
                                                "_",
                                                c,
                                                "_",
                                                d,
                                                sep = ""
                                        )]] <- means_region
                                        
                                } else {
                                        # Skip to the next iteration if the condition is not met.
                                        next
                                }
                                
                        }
                }
        }
}

df_region_subgroup <- bind_rows(subgroup_region) |>
        mutate(subgroup_value = case_when(subgroup == "uni" ~ uni,
                                          subgroup == "gender" ~ gender,
                                          subgroup == "agea" ~ agea,
                                          subgroup == "electorate" ~ electorate,
                                          subgroup == "hinctnta" ~ hinctnta,
                                          subgroup ==  "ctzcntr" ~ ctzcntr,
                                          subgroup == "brncntr" ~ brncntr,
                                          subgroup == "rlgblg" ~ rlgblg,
                                          subgroup == "dscrgrp" ~ dscrgrp,
                                          subgroup == "uemp12m" ~ uemp12m,
                                          subgroup == "mbtru" ~ mbtru)) |>
        mutate(country = NA_character_) |>
        select(level, region, country, year, subgroup, subgroup_value, voted, contplt, 
               badge, demo, bghtprd, sgnptit, bctprd, donprty, pstplonl, volunfp,
               ilglpst, wrkprty, wrkorg) |>
        group_by(level, region, country, year, subgroup, subgroup_value) |>
        summarise(across(voted:wrkorg, ~ if(all(is.na(.))) NA else max(., na.rm = TRUE), .names = "max_{.col}")) |>
        rename_with(~ gsub("^max_", "", .), starts_with("max_"))

##########################################################################
# subgroup analysis: country
##########################################################################   

subgroup_country <- list()

for (a in 1:length(countries_ess)) {
        for (b in 1:length(years_ess)) {
                for (c in 1:length(variables_outcome)) {
                        for (d in 1:length(variables_subgroup)) {
                                
                                        # prepare the dataset
                                        df1 <- df |>
                                                filter(country == countries_ess[a]) |>
                                                filter(year == years_ess[b]) |>
                                                select(
                                                        variables_outcome[c],
                                                        variables_subgroup[d],
                                                        pspwght
                                                )
                                        
                                        # Check if df1 has exactly four columns and none of them are all NA.
                                        if (ncol(df1) == 3 &&
                                            !any(sapply(df1, function(x)
                                                    all(is.na(
                                                            x
                                                    ))))) {
                                                # the design
                                                desing_country <-
                                                        svydesign(
                                                                ids = ~ 1,
                                                                data = df1,
                                                                weights = ~ pspwght
                                                        )
                                                
                                                # the means
                                                means_country <- svyby(
                                                        formula = as.formula(
                                                                paste(
                                                                        "~",
                                                                        variables_outcome[c]
                                                                )
                                                        ),
                                                        na.rm = TRUE,
                                                        by = as.formula(
                                                                paste(
                                                                        "~ ",
                                                                        variables_subgroup[d]
                                                                )
                                                        ),
                                                        design = desing_country,
                                                        FUN = svymean
                                                ) |>
                                                        mutate(
                                                                country = countries_ess[a],
                                                                year = years_ess[b],
                                                                subgroup = variables_subgroup[d],
                                                        )
                                                
                                                
                                                # Store the resulting datasets in the list
                                                subgroup_country[[paste(
                                                        "means_country_",
                                                        a,
                                                        "_",
                                                        b,
                                                        "_",
                                                        c,
                                                        "_",
                                                        d,
                                                        sep = ""
                                                )]] <- means_country
                                                
                                        } else {
                                                # Skip to the next iteration if the condition is not met.
                                                next
                                        }
                                        
                                }
                        }
                }
        }
        
df_country_subgroup <- bind_rows(subgroup_country) |>
        mutate(subgroup_value = case_when(subgroup == "uni" ~ uni,
                                          subgroup == "gender" ~ gender,
                                          subgroup == "agea" ~ agea,
                                          subgroup == "electorate" ~ electorate,
                                          subgroup == "hinctnta" ~ hinctnta,
                                          subgroup ==  "ctzcntr" ~ ctzcntr,
                                          subgroup == "brncntr" ~ brncntr,
                                          subgroup == "rlgblg" ~ rlgblg,
                                          subgroup == "dscrgrp" ~ dscrgrp,
                                          subgroup == "uemp12m" ~ uemp12m,
                                          subgroup == "mbtru" ~ mbtru)) |>
        mutate(level = "country", region = NA_character_,
               subgroup_value = factor(subgroup_value, levels = c("Yes", "No", 
                                                                  "Male", "Female", 
                                                                  "Voted", "Didn't\nVote", "Not\nEligible",
                                                                  "Below\nMedian", "At or Above\nMedian"))) |>
        select(level, region, country, year, subgroup, subgroup_value, voted, contplt, 
               badge, demo, bghtprd, sgnptit, bctprd, donprty, pstplonl, volunfp,
               ilglpst, wrkprty, wrkorg) |>
        group_by(level, region, country, year, subgroup, subgroup_value) |>
        summarise(across(voted:wrkorg, ~ if(all(is.na(.))) NA else max(., na.rm = TRUE), .names = "max_{.col}")) |>
        rename_with(~ gsub("^max_", "", .), starts_with("max_"))

df_all <- rbind(df_europe, df_region, df_country, df_europe_subgroup, df_region_subgroup, df_country_subgroup) |>
        left_join(idea_combined, by = c("level", "region", "country", "year"))

export(df_all, "ess_means.Rdata")