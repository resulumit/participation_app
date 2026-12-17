## Notes

### Reading the plots and tables

**Years.** Each year labels one round of the [European Social Survey](https://www.europeansocialsurvey.org) (ESS). The app uses rounds 1 to 11. Fieldwork can extend beyond that year. ESS data are licensed under [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/).

**Europe.** The app includes 38 countries across all rounds. The countries contributing to an estimate can change from one round to the next. *Europe (same 15 countries)* restricts the comparison to countries that participated in all 11 rounds. A particular question may still be missing in some countries or years. The regions follow the EuroVoc classification.

**Correlation Analysis.** Each point pairs two percentages for the same place and survey year. The points can be years or countries. If they are countries, each year has its own panel, and all countries count equally whatever their population. For example, one point might show the percentage who signed a petition and the percentage who boycotted a product. The two percentages can come from different numbers of respondents. The graph does not show how many people did both. The fitted line summarises the relationship across the points shown in each panel.

**Respondents.** The tables show the number of people with valid answers for each survey estimate. These counts are unweighted. The percentages use survey weights to account for survey design and the composition of the sample. When combining countries, the app also accounts for differences in population size. Missing observations are omitted.

### Two ways of measuring voting

**Voted in the last national election** comes from the ESS. It is the percentage of eligible respondents who reported voting, among those who answered yes or no.

**Turnout (electoral data)** comes from [International IDEA](https://www.idea.int/data-tools/data/voter-turnout-database). It measures votes cast as a percentage of registered voters. The app shows parliamentary, presidential, and European Parliament elections separately. There is no survey respondent count for these figures.

For each type of election, the app carries the last available figure forward until another election is recorded. A figure shown for a survey year may therefore refer to an earlier election. If two elections of the same type took place in one year, the app uses their average. Regional and European averages weight countries by voting-age population.

### Comparing groups

- **Education** uses the highest level of education completed. The higher group includes respondents with a bachelor’s degree or equivalent or a higher qualification. Current enrolment alone does not place someone in that group.
- **Member of a trade union** includes both current and former members in the “Yes” group.
- **Age and household income** (in deciles within each country) use separate medians calculated across respondents from all countries and rounds. Each median is held fixed when you change the country or year. Respondents at the median are included in the higher group.
- **Ever unemployed for more than three months** covers any such period in the respondent’s life.

### About the app

[Resul Umit](https://resulumit.com/) developed the app for teaching and learning in 2023. The [GitHub repository](https://github.com/resulumit/participation_app) includes the app and the code used to prepare the data.

If you use this app in your learning or teaching, I would be very interested to hear from you: what you used it for, what worked, and what did not. You can email me at [resul.umit@durham.ac.uk](mailto:resul.umit@durham.ac.uk).

To report an error or suggest an improvement, you can also [open an issue](https://github.com/resulumit/participation_app/issues) on GitHub.
