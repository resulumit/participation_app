# this script prepares the data for the app, from two sources, kept in _data_raw:
# ess, all rounds in stata format: https://www.europeansocialsurvey.org
# idea, voter turnout database: https://www.idea.int/data-tools/data/voter-turnout-database

# load the required libraries ---------------------------------------------

library(rio)
library(tidyverse)
library(survey)
library(countrycode)

# variables ---------------------------------------------------------------

vars_ess <- c(
        essround = "ESS round",
        cntry = "Country",
        pspwght = "Post-stratification weight including design weight",
        pweight = "Population size weight",
        gndr = "Gender",
        agea = "Age",
        hinctnta = "Household income, in deciles",
        eisced = "Education",
        domicil = "Domicile",
        ctzcntr = "Citizen of country",
        brncntr = "Born in country",
        rlgblg  = "Belonging to particular religion or denomination",
        dscrgrp = "Member of a group discriminated against in this country",
        uemp3m = "Ever unemployed and seeking work for a period more than three months",
        mbtru  = "Member of trade union or similar organisation",
        vote = "Voted in the last national election",
        contplt = "Contacted a politician",
        badge = "Displayed a campaign sticker",
        sgnptit = "Signed a petition",
        donprty = "Donated to a party",
        pbldmn = "Taken part in lawful public demonstration",
        pbldmna = "Attended a demonstration",
        ilglpst = "Participated in illegal protest activities",
        pstplonl = "Posted about politics online",
        bctprd = "Boycotted a product",
        bghtprd = "Bought a product",
        wrkprty = "Worked in political party or action group",
        wrkorg = "Worked in another organisation or association",
        volunfp = "Volunteered for an organisation"
)

vars_outcome <- c("voted", "contplt", "badge", "demo", "bghtprd", "sgnptit", "bctprd",
                  "donprty", "pstplonl", "volunfp", "ilglpst", "wrkprty", "wrkorg")

vars_subgroup <- c("uni", "gender", "agea", "electorate", "hinctnta", "ctzcntr", "brncntr",
                   "rlgblg", "dscrgrp", "uemp3m", "mbtru")

vars_turnout <- c("voted_par", "voted_pre", "voted_ep")

# years and regions -------------------------------------------------------

# one year for each round, in order
years_ess <- c(2002, 2004, 2006, 2008, 2010, 2012, 2014, 2016, 2018, 2020, 2023)

# regions as defined by eurovoc
western <- c("Austria", "Belgium", "France", "Germany", "Ireland", "Luxembourg",
             "Netherlands", "Switzerland", "United Kingdom")

central_eastern <- c("Albania", "Bulgaria", "Croatia", "Czechia", "Estonia", "Hungary",
                     "Kosovo", "Latvia", "Lithuania", "Montenegro", "North Macedonia",
                     "Poland", "Romania", "Russia", "Serbia", "Slovakia", "Slovenia",
                     "Ukraine")

southern <- c("Cyprus", "Greece", "Italy", "Portugal", "Spain", "Turkey")

northern <- c("Denmark", "Finland", "Iceland", "Norway", "Sweden")

# import ess --------------------------------------------------------------

import_ess <- function(file) {

        data <- import(file)

        # round 10 self-completion does not have rlgblg
        # those who do not belong to a religion are tagged as "a" in rlgdnm
        if (!"rlgblg" %in% names(data)) {
                data <- data |>
                        mutate(rlgblg = case_when(!is.na(rlgdnm) ~ 1,
                                                  haven::na_tag(rlgdnm) == "a" ~ 2))
        }

        # not every question is in every round
        data[setdiff(names(vars_ess), names(data))] <- NA

        return(data[, names(vars_ess)])
}

files_ess <- list.files("_data_raw/ess", pattern = "\\.dta$", full.names = TRUE)

df_raw <- lapply(files_ess, import_ess) |>
        do.call(what = rbind)

# clean ess ---------------------------------------------------------------

# don't know, refusal, and no answer are treated as missing
df <- df_raw |>
        mutate(
                year = years_ess[essround],
                country = countrycode(cntry, origin = "iso2c", destination = "country.name",
                                      custom_match = c("XK" = "Kosovo")),
                region = case_when(country %in% western ~ "Western Europe",
                                   country %in% central_eastern ~ "Central and Eastern Europe",
                                   country %in% southern ~ "Southern Europe",
                                   country %in% northern ~ "Northern Europe",
                                   TRUE ~ "Other")
        ) |>
        filter(country != "Israel") |>
        mutate(
                # those who were not eligible to vote are not in the turnout
                voted = case_when(vote == 1 ~ 1,
                                  vote == 2 ~ 0),
                electorate = case_when(vote == 1 ~ "Voted",
                                       vote == 2 ~ "Didn't\nVote",
                                       vote == 3 ~ "Not\nEligible"),

                # the question has a new wording since round 10
                demo = if_else(year < 2020, pbldmn, pbldmna),

                # bachelor's degree or above
                uni = case_when(eisced %in% c(6, 7) ~ "Yes",
                                eisced %in% 0:5 ~ "No"),
                gender = case_when(gndr == 1 ~ "Male",
                                   gndr == 2 ~ "Female"),

                # medians across all respondents, in all countries and rounds
                agea = case_when(agea < median(agea, na.rm = TRUE) ~ "Below\nMedian",
                                 agea >= median(agea, na.rm = TRUE) ~ "At or Above\nMedian"),
                hinctnta = case_when(hinctnta < median(hinctnta, na.rm = TRUE) ~ "Below\nMedian",
                                     hinctnta >= median(hinctnta, na.rm = TRUE) ~ "At or Above\nMedian"),

                # current and previous members
                mbtru = case_when(mbtru %in% c(1, 2) ~ "Yes",
                                  mbtru == 3 ~ "No"),

                across(c(ctzcntr, brncntr, rlgblg, dscrgrp, uemp3m),
                       ~ case_when(. == 1 ~ "Yes",
                                   . == 2 ~ "No")),
                across(all_of(setdiff(vars_outcome, "voted")),
                       ~ case_when(. == 1 ~ 1,
                                   . == 2 ~ 0))
        ) |>
        select(region, country, year, pspwght, pweight, domicil,
               all_of(vars_subgroup), all_of(vars_outcome)) |>
        
        # drop the subgroups without any variation in a country and year
        # for example, education is not harmonised for some countries in early rounds
        group_by(country, year) |>
        mutate(across(all_of(vars_subgroup), 
                      ~ if (n_distinct(.) == 1) NA_character_ else .)) |>
        ungroup()

# countries in every round, to compare the same countries over time
countries_same <- df |>
        distinct(country, year) |>
        count(country) |>
        filter(n == length(years_ess)) |>
        pull(country)

# import and clean idea ---------------------------------------------------

df_idea <- import("_data_raw/idea_export_voter_turnout_database_region.xlsx") |>
        mutate(country = countrycode(ISO2, origin = "iso2c", destination = "country.name",
                                     custom_match = c("KV" = "Kosovo"), warn = FALSE),
               year = as.numeric(substr(Year, start = 1, stop = 4)),
               turnout = parse_number(`Voter Turnout`) / 100,
               population = parse_number(`Voting age population`),
               election = case_when(`Election Type` == "Parliamentary" ~ "voted_par",
                                    `Election Type` == "Presidential" ~ "voted_pre",
                                    `Election Type` == "EU Parliament" ~ "voted_ep")) |>
        filter(country %in% df$country) |>

        # if there are two elections of the same type in a year, take the average
        group_by(country, year, election) |>
        summarise(across(c(turnout, population), ~ mean(., na.rm = TRUE)), .groups = "drop") |>
        group_by(country, year) |>
        mutate(population = mean(population, na.rm = TRUE)) |>
        ungroup() |>
        pivot_wider(names_from = "election", values_from = "turnout")

# each year has the most recent election, going back to five years before the first round
df_turnout <- expand_grid(country = unique(df$country),
                          year = (min(years_ess) - 5):max(years_ess)) |>
        left_join(df_idea, by = c("country", "year")) |>
        left_join(distinct(df, country, region), by = "country") |>
        group_by(country) |>
        arrange(year) |>
        fill(population, all_of(vars_turnout)) |>
        ungroup() |>
        filter(year %in% years_ess)

# calculate turnout -------------------------------------------------------

# averages are weighted by voting age population
calculate_turnout <- function(data, groups) {

        data |>
                group_by(across(all_of(groups))) |>
                summarise(across(all_of(vars_turnout),
                                 ~ sum(. * population, na.rm = TRUE) /
                                         sum(population[!is.na(.)], na.rm = TRUE)),
                          .groups = "drop") |>
                mutate(across(all_of(vars_turnout), ~ if_else(is.nan(.), NA_real_, .)))
}

turnout_all <- bind_rows(
        europe = calculate_turnout(df_turnout, "year"),
        europe_same = df_turnout |>
                filter(country %in% countries_same) |>
                calculate_turnout("year"),
        region = calculate_turnout(df_turnout, c("region", "year")),
        country = df_turnout |>
                select(country, year, all_of(vars_turnout)),
        .id = "level"
)

# calculate means ---------------------------------------------------------

# pweight is constant within countries, so the same weights work at every level
calculate_means <- function(data, outcome, groups) {

        # keep the valid answers only, otherwise svyby returns 0 for groups without any
        data <- data |>
                filter(if_all(all_of(c(outcome, groups)), ~ !is.na(.)))

        if (nrow(data) == 0) {
                return(NULL)
        }

        design_ess <- svydesign(
                ids = ~ 1,
                data = data,
                weights = ~ pspwght * pweight
        )

        means_ess <- svyby(
                formula = reformulate(outcome),
                by = reformulate(groups),
                design = design_ess,
                FUN = svymean
        ) |>
                as_tibble() |>
                rename(mean = all_of(outcome))

        # number of respondents
        n_ess <- data |>
                count(across(all_of(groups)))

        return(left_join(means_ess, n_ess, by = groups))
}

groups_level <- list(europe = "year",
                     europe_same = "year",
                     region = c("region", "year"),
                     country = c("country", "year"))

means_list <- list()

# na is for everyone, without any subgroups
for (i in names(groups_level)) {
        for (j in years_ess) {

                df_year <- df |>
                        filter(year == j)

                if (i == "europe_same") {
                        df_year <- df_year |>
                                filter(country %in% countries_same)
                }

                for (k in vars_outcome) {
                        for (l in c(NA, vars_subgroup)) {

                                means_ess <- calculate_means(
                                        data = df_year,
                                        outcome = k,
                                        groups = c(groups_level[[i]], na.omit(l))
                                )

                                if (is.null(means_ess)) {
                                        next
                                }

                                means_list[[paste(i, j, k, l, sep = "_")]] <- means_ess |>
                                        rename(any_of(c(subgroup_value = na.omit(l)))) |>
                                        mutate(level = i, outcome = k, subgroup = l)
                        }
                }
        }
}

# combine and export ------------------------------------------------------

# for each outcome, there is the mean, standard error (_se), and number of respondents (_n)
ess_means <- bind_rows(means_list) |>
        mutate(subgroup_value = factor(subgroup_value, levels = c("Yes", "No",
                                                                  "Male", "Female",
                                                                  "Voted", "Didn't\nVote", "Not\nEligible",
                                                                  "Below\nMedian", "At or Above\nMedian"))) |>
        pivot_wider(id_cols = c("level", "region", "country", "year", "subgroup", "subgroup_value"),
                    names_from = "outcome", values_from = c("mean", "se", "n"),
                    names_glue = "{outcome}_{.value}") |>
        rename_with(~ gsub("_mean$", "", .), ends_with("_mean")) |>
        arrange(level, region, country, subgroup, subgroup_value, year) |>
        left_join(turnout_all, by = c("level", "region", "country", "year"))

export(ess_means, "ess_means.Rdata")
