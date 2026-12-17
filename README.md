# Political Participation in Europe

A Shiny app to explore how people take part in politics across Europe, with data from 38 countries across 11 survey rounds labelled 2002 to 2023. It is designed for teaching and learning, and does not require any experience with statistics or programming.

The app is available at <https://resulumit-participation.share.connect.posit.cloud>.

## What you can explore

- **Longitudinal Analysis** shows how participation changes over time.
- **Subgroup Analysis** lets you compare groups within a population.
- **Correlation Analysis** lets you see whether two percentages rise and fall together, over the years or across countries.

Each analysis has a plot, which you can download, and a table. Choose a country, a region, or Europe. The *Notes* tab explains how the figures are calculated and which comparisons are available.

## Teaching with the app

You can plan an exercise in advance or follow up a question that comes up in class. Before opening the plot, ask students what they expect to see and why. Once they have seen the data, give them a chance to revisit their explanation.

### A question for a lecture

Did boycotting products become more common in Europe between 2012 and 2014?

In *Longitudinal Analysis*, select *Boycotted a product*. Look at *Europe*, then switch to *Europe (same 15 countries)*. Use the table to compare the size of the change. Which countries are we comparing each time? Which comparison would students use to answer the original question, and why?

### A question for small groups

In years when more people sign petitions, do more people also boycott products?

Ask each group to choose a country and explain its prediction. In *Correlation Analysis*, select the two activities and several years. Then set *Each Point Is* to *A country*, and see whether countries where more people sign petitions also have more boycotting. Have groups compare their plots and suggest another explanation for the pattern they see. What further evidence would help them choose between explanations?

### Following a question as it arises

If a student suggests that a pattern might be different in another country or among a particular group, ask them to explain why. Change the country or use *Subgroup Analysis* to explore their suggestion while the discussion is still fresh.

Feel free to adapt these activities to your students and subject. The app explains what each point represents and how the figures are produced. You can decide when to discuss the limits of a comparison. For example, you might invite students to work out whether the pattern in a scatter plot supports a causal explanation before offering your own interpretation.

## Data

| Source | Used for |
|---|---|
| [European Social Survey](https://www.europeansocialsurvey.org) (ESS), rounds 1 to 11 | Participation and respondent subgroups |
| [International IDEA](https://www.idea.int/data-tools/data/voter-turnout-database), Voter Turnout Database | Turnout in elections |

A few things to keep in mind:

- Percentages from the ESS are weighted.
- Not every country took part in every round, and not every question was asked in every round. Changes in the averages for Europe and its regions can therefore reflect changes in the countries included.
- ESS respondents report their own participation. International IDEA records turnout from election results. The two sources measure voting differently.

See [the app notes](notes.md) for the definitions and [the data preparation script](data_cleaning.R) for cleaning, recoding, and weighting. ESS data are licensed under [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/). Check the terms of use and citation requirements for each dataset before reusing it.

## Files

| File | Content |
|---|---|
| `app.R` | The app |
| `R/labels.R` | Names of the variables and subgroups |
| `R/dropdowns.R` | Dropdown menus |
| `R/plots.R` | Plots |
| `R/tables.R` | Tables |
| `R/messages.R` | Messages shown when there is nothing to plot |
| `R/downloads.R` | Download buttons for the plots |
| `data_cleaning.R` | Prepares the data for the app |
| `notes.md` | Text of the *Notes* tab |

## Running the app on your computer

The data are not included in this repository, so they need to be downloaded and prepared once.

1. Install [R](https://www.r-project.org), download or clone this repository, and open R in its main directory. Install the packages below.

   ```r
   install.packages(c("rio", "tidyverse", "shiny", "shinyWidgets", "markdown",
                      "survey", "countrycode", "haven"))
   ```

2. Download the files for rounds 1 to 11 from the ESS website, in Stata format (`.dta`), into `_data_raw/ess`. Round 10 has two files, as some countries used self-completion questionnaires.

3. Download the Voter Turnout Database from the IDEA website, and save it as `_data_raw/idea_export_voter_turnout_database_region.xlsx`.

4. Run `data_cleaning.R`. This can take a while, but is needed only once.

5. Start the app with `shiny::runApp()`.

To add a survey variable, check its coding across rounds. Update the import list, recoding, and relevant outcome or subgroup list in `data_cleaning.R`. Add its label in `R/labels.R` and document any choices in `notes.md`. Rebuild the data and check both the plot and table before teaching with it.

## Feedback

If you use this app in your learning or teaching, I would be very interested to hear from you: what you used it for, what worked, and what did not. You can email me at [resul.umit@durham.ac.uk](mailto:resul.umit@durham.ac.uk).

To report an error or suggest an improvement, you can also [open an issue](https://github.com/resulumit/participation_app/issues) on GitHub.
