# labels ------------------------------------------------------------------

# to add a variable, include it in data_cleaning.R first, and then give it a label here

subgroup_labels <- c(
        "uni" = "University graduate",
        "gender" = "Gender",
        "agea" = "Age",
        "electorate" = "Electorate",
        "hinctnta" = "Household income",
        "ctzcntr" = "Citizen of country",
        "brncntr" = "Born in country",
        "rlgblg" = "Belongs to religion or denomination",
        "dscrgrp" = "Member of a group discriminated against in country",
        "uemp3m" = "Ever unemployed for more than three months",
        "mbtru" = "Member of a trade union"
)

participation_labels <- c(
        "demo" = "Attended a demonstration",
        "bghtprd" = "Bought a product",
        "bctprd" = "Boycotted a product",
        "contplt" = "Contacted a politician",
        "badge" = "Displayed campaign sticker",
        "donprty" = "Donated to a party",
        "ilglpst" = "Participated in illegal protest activities",
        "pstplonl" = "Posted about politics online",
        "sgnptit" = "Signed a petition",
        "volunfp" = "Volunteered for an organisation",
        "voted" = "Voted in the last national election",
        "wrkprty" = "Worked in a political party or action group",
        "wrkorg" = "Worked in another organization or association"
)

# from electoral data, so not available for subgroups
turnout_labels <- c(
        "voted_par" = "Turnout: parliamentary (electoral data)",
        "voted_pre" = "Turnout: presidential (electoral data)", 
        "voted_ep" = "Turnout: European (electoral data)"
)

all_labels <- c(participation_labels, turnout_labels)

# dropdowns show the labels, but return the variable names
label_choices <- function(labels) {
        
        setNames(names(labels), labels)
}
