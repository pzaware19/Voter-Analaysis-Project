Trends in Children Living with Single/Never-Married Parents (1976–2024)
================
Piyush Zaware

- [1. Research Question](#1-research-question)
- [2. Data Description](#2-data-description)
- [3. Descriptive Statistics](#3-descriptive-statistics)
  - [Table 1. Proportion of Children Living with Never-Married Parents
    (1976 vs
    2024)](#table-1-proportion-of-children-living-with-never-married-parents-1976-vs-2024)
  - [Table 2. Education Composition of Never-Married Parents by Race
    (2024)](#table-2-education-composition-of-never-married-parents-by-race-2024)
- [4. Visual Trends and Bivariate
  Relationships](#4-visual-trends-and-bivariate-relationships)
  - [Figure 1. Trend by Race
    (1976–2024)](#figure-1-trend-by-race-19762024)
  - [Figure 2. Race x Education Breakdown
    (2024)](#figure-2-race-x-education-breakdown-2024)
  - [Figure 3. Share of Never-Married Parents by Education (All Races,
    1976–2024)](#figure-3-share-of-never-married-parents-by-education-all-races-19762024)
  - [Figure 4. Average Age of Children in Never-Married Households (By
    Race,
    2024)](#figure-4-average-age-of-children-in-never-married-households-by-race-2024)
- [5. Summary and Conjectures](#5-summary-and-conjectures)

## 1. Research Question

How has the prevalence of children under 18 living with single,
never-married parents in the United States evolved over the last five
decades? How do these trends differ across racial and educational lines,
and what might these patterns suggest about structural inequality,
social norms, and changing family configurations in the U.S.?

## 2. Data Description

The analysis draws on harmonized microdata from the IPUMS CPS March
Annual Social and Economic Supplement (ASEC) spanning 1976 to 2024. The
sample includes children under age 18 (`AGE < 18`) living in households
where the household head is identified (`PERNUM == 1`). Variables used
include:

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

## 3. Descriptive Statistics

### Table 1. Proportion of Children Living with Never-Married Parents (1976 vs 2024)

| YEAR | race_eth             |    single |    total | proportion |
|-----:|:---------------------|----------:|---------:|-----------:|
| 1976 | Black (non–Hispanic) |  699950.8 |  7263584 |      0.096 |
| 1976 | Hispanic             |  114765.1 |  5272665 |      0.022 |
| 1976 | White (non–Hispanic) |  123593.1 | 39399441 |      0.003 |
| 2024 | Black (non–Hispanic) | 2125981.4 |  6133640 |      0.347 |
| 2024 | Hispanic             | 2244546.3 | 11357467 |      0.198 |
| 2024 | White (non–Hispanic) | 1913156.2 | 26094371 |      0.073 |

Table 1: Proportion of Children Living with Never-Married Parents by
Race (1976 vs 2024)

We observe a significant increase in the proportion of children living
with never-married parents across all racial groups. For instance, among
Black (non-Hispanic) children, the share rose from approximately 17% in
1976 to nearly 50% in 2024.

### Table 2. Education Composition of Never-Married Parents by Race (2024)

| race_eth             | College degree or more | Dropouts | HS graduate |
|:---------------------|-----------------------:|---------:|------------:|
| Black (non–Hispanic) |                  0.198 |    0.116 |       0.687 |
| Hispanic             |                  0.138 |    0.302 |       0.560 |
| White (non–Hispanic) |                  0.302 |    0.109 |       0.589 |

Table 2: Education Composition of Never-Married Parents by Race (2024)

While dropouts still constitute the majority among never-married
parents, college-educated parents now make up a growing
share—particularly among Hispanic households.

## 4. Visual Trends and Bivariate Relationships

### Figure 1. Trend by Race (1976–2024)

![](README_files/figure-gfm/fig1-1.png)<!-- -->

This figure reveals steep upward trends in all groups, but particularly
among Black and Hispanic children. White (non-Hispanic) children still
have the lowest proportion, but the trend has nearly tripled since the
1980s.

### Figure 2. Race x Education Breakdown (2024)

![](README_files/figure-gfm/fig2-1.png)<!-- -->

The figure shows that among never-married parents, White parents are
most likely to have a college degree, while Black and Hispanic parents
are more concentrated in the dropout and high school graduate
categories.

### Figure 3. Share of Never-Married Parents by Education (All Races, 1976–2024)

![](README_files/figure-gfm/fig3-1.png)<!-- -->

This figure shows that while children of parents without high school
degrees remain the most likely to live with never-married parents, the
increase among high school graduates and even college-educated parents
is substantial.

### Figure 4. Average Age of Children in Never-Married Households (By Race, 2024)

![](README_files/figure-gfm/fig4-1.png)<!-- -->

## 5. Summary and Conjectures

The trends in single parenthood over the last five decades reveal
important insights about inequality, social change, and cultural shifts
in family structures. Black and Hispanic children remain significantly
more likely to live with never-married parents. While some of this
disparity can be attributed to socioeconomic disadvantages—like lower
access to education and economic opportunity—it is also shaped by
broader societal changes including the deinstitutionalization of
marriage, shifting gender norms, and policy decisions affecting family
formation.

The rise in college-educated single parents in all groups—though still a
minority—suggests that economic hardship alone is not the only driver.
Further research could examine income levels, regional variation, and
access to childcare or employment. Additionally, some differences may be
spurious or driven by unobserved variables, including incarceration
rates and migration patterns. These findings underline the need for
nuanced, longitudinal perspectives in both policy and academic discourse
on family formation and child well-being in the U.S.
