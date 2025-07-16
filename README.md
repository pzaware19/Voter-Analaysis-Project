Trends in Children Living with Single/Never-Married Parents (1976–2024)
================
Piyush Zaware

- [1. Research Question](#1-research-question)
- [2. Data Description](#2-data-description)

## 1. Research Question

How has the prevalence of children under 18 living with single,
never-married parents in the United States evolved over the last five
decades? How do these trends differ across racial and educational lines,
and what might these patterns suggest about structural inequality,
social norms, and changing family configurations in the U.S.?

## 2. Data Description

The Current Population Survey (CPS) is one of the most important
household surveys in the United States, jointly conducted by the U.S.
Census Bureau and the Bureau of Labor Statistics (BLS). It serves as the
primary source of labor force statistics for the U.S. population and
underpins many key national economic indicators — including the monthly
unemployment rate.

Each CPS monthly microdata file contains rich individual- and
household-level data. The structure is hierarchical, with individuals
nested within households.

Individual-Level Variables (person unit of analysis):

Demographics: age, sex, race, Hispanic origin, marital status Education:
highest level completed, school enrollment Employment: labor force
status (employed, unemployed, not in labor force), hours worked,
industry, occupation, earnings (basic), unemployment duration Program
Participation: SNAP, TANF, school lunch programs (in supplements)

Household-Level Variables:

Household income (in supplements) Number of persons in the household
Housing tenure (own/rent), region/state/county identifiers Survey
weights

The analysis that I plan draws on harmonized microdata from the IPUMS
CPS March Annual Social and Economic Supplement (ASEC) spanning 1976 to
2024. The sample includes children under age 18 (`AGE < 18`) living in
households where the household head is identified (`PERNUM == 1`).
Variables used include:

- `MARST` (marital status of household head)
- `HISPAN` and `RACE` (to create racial/ethnic categories)
- `EDUC` (for educational attainment of the household head)
- `RELATE` (to identify children)
- `ASECWT` (sampling weights for national representativeness)

Never-married parents were defined as household heads where
`MARST == 6`. Race/ethnicity was grouped into three categories: White
(non-Hispanic), Black (non-Hispanic), and Hispanic. Education was
collapsed into three levels based on the general education code derived
from `EDUC`: Dropouts (\<HS), High School Graduates, and College Degree
or More.
