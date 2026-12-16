## Notes

### Data Sources:

The data for this application is derived from two publicly available sources:

- [European Social Survey](https://ess-search.nsd.no/) (ESS): This survey is conducted roughly every two years since 2002, with over 20 European countries participating in each wave. The most recent wave (11th) was conducted in 2023. While some countries have participated in all waves, others have only participated once or a few times. Additionally, not all survey questions are asked every year. Therefore, certain combinations of variables, countries, and years may lead to unexpected results. It is licensed under [CC BY-NC-SA 4.0](https://creativecommons.org/licenses/by-nc-sa/4.0/).

- [International IDEA](https://www.idea.int/data-tools/data/voter-turnout-database) (IDEA): This organisation provides electoral data, including voter turnout figures. The data from IDEA has been weighted by population size to create averages for Europe and European regions.

### Variable Notes:

- "Voted in the last election": This variable refers to the respondent's participation in the most recent parliamentary or presidential election.

- "Turnout: ... (electoral data)": These variables represent the percentage of eligible voters who participated in the most recent relevant election type. The data for these variables is sourced from IDEA, where "European" refers to turnout in elections for the European Parliament. The continent and region-level averages are estimated based on electorate weights.

- "Member of a trade union": This variable combines responses of "Yes, currently" and "Yes, previously" into a single "Yes" category.

- "Age" and "Household Income": The subgroups for these variables were created using the median values across all observations --- respectively 48 and 5.

- Countries are classified into regions as defined by EuroVoc. 

### App:

This application was developed by [Resul Umit](https://resulumit.com/) (2023) for teaching and learning purposes. The code behind the app is available at [https://github.com/resulumit/participation_app]().
