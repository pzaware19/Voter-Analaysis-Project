Maharashtra 2024 Elections: Female Turnout Analysis
================
Piyush Zaware

- [Project Description](#project-description)
- [Data Import](#data-import)
- [Function Definitions](#function-definitions)
- [Data Cleaning and Transformation](#data-cleaning-and-transformation)
- [Visualizing Female Turnout](#visualizing-female-turnout)
- [Party-wise Female Turnout](#party-wise-female-turnout)
- [Average Female Voter Turnout vs
  Party](#average-female-voter-turnout-vs-party)
- [Alliance-wise Summary](#alliance-wise-summary)
- [Average Female Turnout Rate by
  Alliance](#average-female-turnout-rate-by-alliance)
- [Female vs Male turnout](#female-vs-male-turnout)
- [Party wise wins in constituencies where Female turnout was more than
  male
  turnout](#party-wise-wins-in-constituencies-where-female-turnout-was-more-than-male-turnout)
- [Conclusion](#conclusion)
- [Reflection](#reflection)
- [Scope for Future work](#scope-for-future-work)
- [References](#references)

## Project Description

This project investigates female voter turnout in the 2024 Maharashtra
State Legislative Assembly elections in India. Maharashtra is India’s
second most populous state and its top contributor to gross state
domestic product (GSDP) which is a good metric of economic prosperity.
Like the United States, India has both federal (national) and state
legislatures, and this election pertains to the state’s law making body.

Historically, India has experienced significant gender gaps in voter
participation. While legal suffrage has existed for all adults since
independence in 1947, sociocultural barriers, lack of access, mobility
constraints, and lower political engagement among women have contributed
to lower turnout rates compared to men. Although the gender gap has
narrowed in recent years, especially due to targeted mobilization
campaigns and female centric welfare schemes, disparities remain in many
regions.

I focus on female voter participation in this study because it offers
critical insights into the effectiveness of such mobilization efforts,
and because women now represent a growing share of India’s electorate
whose preferences can shape electoral outcomes. Understanding which
parties or alliances benefit from high female turnout can inform both
policy design and campaign strategy, especially as gender sensitive
welfare programs become more prominent in Indian politics. This becomes
very important in the backdrop of most state level governments adopting
women centric populist direct cash transfer schemes.

Now an alliance named ‘Mahayuti’ comprising of Bharatiya Janata Party,
Nationalist Congress Party, Shiv Sena and other minor parties were the
incumbents prior to election, while another alliance named ‘MVA’
comprising of Indian National Congress, Nationalist Congress Party-
Sharadchandra Pawar, Shiv Sena (Uddhav Balasaheb Thackeray) and few
other minor parties were in opposition. In the build up to 2024 Assembly
elections the ruling alliance announced a Direct bank transfer women
empowerment scheme named ‘Laadki Bahin Yojana’. In the build up to
elections I had written an opinion in one of India’s premier newspaper
[the link is attached
here](https://www.thehindu.com/opinion/op-ed/maharashtras-populist-gamble-with-the-ladki-bahin-scheme/article68724617.ece).
Now, political pundits argue that this scheme proved to be a gamechanger
as female voters voted in the favor of Mahayuti. Hence my hypothesis

> **Which party benefited the most due to female voters, was the women
> empowerment scheme in favour of the ruling alliance?**

## Data Import

I have analysed dataset which comprises mainly of three different
datafiles, first being the assembly wise datafile, second being the
election result data which helped me identify which party won in which
constituency seat nad last was the electorate and voter roll
composition. Kaggle helped me with getting this
[data](https://www.kaggle.com/datasets/vishwajeetmjadhav/maharashtra-assembly-election-2024-result-dataset?select=male_female_voter_election_result.csv)

## Function Definitions

In this I have defined some custom functions, one function to generate
female voter turnout that will ease my future work instead of manually
coding every single block and calculating it, I have defined a function
to do the work. Another function is to extrat the winning candidates and
winning parties by every constituency and lastly a function that will
assign quantiles to generate a distribution

``` r
compute_female_turnout <- function(df) 
{df %>% mutate( Total_Percentage = as.numeric(gsub("%", "", `Total Percentage`)), #function to generate female voter turnout
Female_Turnout_Rate = `Voters Female` / `Electors Female`) #I am using `` because these column names have space in the dataframe
}

extract_winners <- function(results_df) {results_df %>% group_by(`AC No`) %>% 
arrange(desc(`Total Votes`)) %>% 
slice(1) %>% ungroup() %>% select(`AC No`, Party, `Total Votes`)} #function written to get the winnwers name by every constituency

assign_quantiles <- function(df, rate_col, label_col) {
  cutoffs <- quantile(df[[rate_col]], probs = c(0.25, 0.5, 0.75), na.rm = TRUE)
  df <- df %>%
    mutate(
      !!label_col := cut(
        .data[[rate_col]],
        breaks = c(-Inf, cutoffs, Inf),
        labels = c("Low", "Medium", "High", "Very High"),
        include.lowest = TRUE
      )
    )                     #function that assigns quantiles and creates a new factor column with the quantile categories 
  return(df)
}
```

## Data Cleaning and Transformation

This is the data cleaning chunk where several inputs are given to custom
functions and I generate a table which gives me the Female turnout rate
for every constituency across Maharashtra.

``` r
gender_voter <- compute_female_turnout(gender_voter) # giving input to our earlier custom function to generate female voter turnout rate for each constituency
female_turnout_table <- gender_voter %>% 
select(`AC No`, `AC Name`, Female_Turnout_Rate) %>% 
  arrange(desc(Female_Turnout_Rate)) %>% as_tibble() 
                            # keeping only select columns and then arranging by descending order of female turnout rate

knitr::kable(                                            
  dplyr::bind_rows(
    dplyr::slice_head(female_turnout_table, n = 5), # the entire table was a lot bigger so I choose to only have top 5 and bottom 5                                           #https://stackoverflow.com/questions/79630840/how-do-i-label-averages-row-without-wrecking-my-kable
    dplyr::slice_tail(female_turnout_table, n = 5)             # https://haozhu233.github.io/kableExtra/awesome_table_in_html.html
  ),
  digits = 3,
  caption = "Top and Bottom 5 Constituencies by Female Turnout Rate"
)
```

| AC No | AC Name      | Female_Turnout_Rate |
|------:|:-------------|--------------------:|
|   275 | KARVIR       |               0.837 |
|   273 | KAGAL        |               0.815 |
|    74 | CHIMUR       |               0.809 |
|    73 | BRAHMAPURI   |               0.797 |
|   104 | SILLOD       |               0.794 |
|   209 | SHIVAJINAGAR |               0.515 |
|   213 | HADAPSAR     |               0.499 |
|   140 | AMBERNATH    |               0.488 |
|   186 | MUMBADEVI    |               0.484 |
|   187 | COLABA       |               0.474 |

Top and Bottom 5 Constituencies by Female Turnout Rate

This table lists the top and bottom five constituencies in Maharashtra
by female voter turnout rate during the 2024 state elections. <br> 1. At
the top, we see constituencies like **Karvir (83.7%)**, **Kagal
(81.5%)**, and **Chimur (80.9%)**, all of which are predominantly rural
or semi-rural regions. <br> 2. At the bottom, we observe major urban
constituencies such as **Colaba (47.4%)**, **Mumbadevi**, and
**Hadapsar** all located in cities like Mumbai and Pune showing
significantly lower turnout among women. <br>

In India, much like in many developing democracies, urban women often
face lower voter turnout rates than rural women, a reversal of what one
might expect in the U.S., where urban areas tend to have higher
political engagement overall. This counterintuitive pattern reflects
several factors: <br> 1. Urban apathy or alienation from local politics,
especially among working women. <br> 2. Migration patterns, where many
urban residents, particularly women, are not registered in the city
where they live. <br> 3. Stronger mobilization efforts in rural areas,
where political parties often target women through welfare schemes and
community based campaigns. <br>

This contrast between **Karvir/Kagal** and **Colaba/Mumbadevi** suggests
that the ruling coalition’s “Laadki Bahin Yojana” (a direct cash
transfer scheme for women) may have had greater resonance in rural
communities where households are more dependent on state support, and
voting is more tightly linked to direct benefits. This has policy
implications: rural women may be more responsive to welfare linked
incentives, while urban women may need different forms of engagement
such as workplace or transit based outreach, or digital platforms for
civic participation.

## Visualizing Female Turnout

I have generated a visualizing plot to visualise the female turnout
rate’s quantile classifcation

``` r
gender_voter <- assign_quantiles(gender_voter, "Female_Turnout_Rate", "Female_Turnout_Category")  #assinging the custom function quantiles to gender voter data

ggplot(gender_voter, aes(x = Female_Turnout_Rate, fill = Female_Turnout_Category)) +
  geom_histogram(bins = 20, color = "white", alpha = 0.8) +
  scale_fill_manual(
    values = c("Low" = "grey", "Medium" = "grey28", "High" = "grey62", "Very High" = "black"),#used grey theme to depict it well https://www.nceas.ucsb.edu/sites/default/files/2020-04/colorPaletteCheatsheet.pdf     
    name = "Female Turnout Level"
  ) + labs(
    title = "Female Voter Turnout Distribution by Quantile Category",
    x = "Female Turnout Rate",
    y = "Count"
  ) +
  theme_grey() +
  theme(legend.position = "bottom")
```

![](README_files/figure-gfm/plot_histogram-1.png)<!-- -->

The histogram above shows the distribution of female voter turnout rates
across Maharashtra’s assembly constituencies, categorized into quartiles
labeled as “Low”, “Medium”, “High”, and “Very High”. The distribution is
right skewed, with a concentration of constituencies in the higher
turnout brackets. While a small number of constituencies had low female
turnout rates (below 55%), the majority recorded rates above 65%, with a
noticeable spike between 70% and 75%. This suggests that female
electoral participation was relatively robust in most constituencies.

## Party-wise Female Turnout

Now, I shift towards my main research question, about the party-wise
female turnout rate which is performed below.

``` r
top_party <- extract_winners(results_2024) #this helps get winning party in each constituency, agian we use cutom function that we created earlier

merged_data <- gender_voter %>% left_join(top_party, by = "AC No") #merging the winning party with female turnout data and storing it in a df

party_female_turnout <- merged_data %>% 
group_by(Party) %>%summarise(Constituency_Wins = n(), 
Avg_Female_Turnout = round(mean(Female_Turnout_Rate, na.rm = TRUE), 3), #instead of using styler I manually indented this block
Median_Female_Turnout = round(median(Female_Turnout_Rate, na.rm = TRUE), 3)) %>% arrange(desc(Avg_Female_Turnout))
                        #arranging in descending order of partywise female voter turnout rate percentages 
knitr::kable(party_female_turnout, caption = "Female Turnout Summary by Winning Party")
```

| Party                                           | Constituency_Wins | Avg_Female_Turnout | Median_Female_Turnout |
|:------------------------------------------------|------------------:|-------------------:|----------------------:|
| Peasants And Workers Party of India             |                 1 |              0.774 |                 0.774 |
| Jan Surajya Shakti                              |                 2 |              0.763 |                 0.763 |
| Rajarshi Shahu Vikas Aghadi                     |                 1 |              0.763 |                 0.763 |
| Communist Party of India (Marxist)              |                 1 |              0.751 |                 0.751 |
| Rashtriya Samaj Paksha                          |                 1 |              0.717 |                 0.717 |
| Independent                                     |                 2 |              0.709 |                 0.709 |
| Nationalist Congress Party                      |                41 |              0.682 |                 0.690 |
| All India Majlis-E-Ittehadul Muslimeen          |                 1 |              0.680 |                 0.680 |
| Shiv Sena                                       |                57 |              0.667 |                 0.682 |
| Nationalist Congress Party- Sharadchandra Pawar |                10 |              0.664 |                 0.674 |
| Indian National Congress                        |                16 |              0.648 |                 0.653 |
| Bharatiya Janata Party                          |               132 |              0.645 |                 0.651 |
| Shiv Sena (Uddhav Balasaheb Thackeray)          |                20 |              0.610 |                 0.607 |
| Rashtriya Yuva Swabhiman Party                  |                 1 |              0.561 |                 0.561 |
| Samajwadi Party                                 |                 2 |              0.538 |                 0.538 |

Female Turnout Summary by Winning Party

The table summarizes the average and median female voter turnout rates
in assembly constituencies won by each political party. Notably, smaller
or regional parties such as the Peasants and Workers Party of India, Jan
Surajya Shakti, and Rajarshi Shahu Vikas Aghadi recorded the highest
average female turnout above 76% in their winning seats. Among major
parties, the Nationalist Congress Party (NCP) leads with an average
female turnout of approximately 68.2% across the 41 constituencies it
won, followed by Shiv Sena (67%) and NCP - Sharadchandra Pawar (66.4%).
In contrast, the Bharatiya Janata Party (BJP), despite winning 132
seats, had a comparatively lower average female turnout (64.5%), and
Shiv Sena (UBT) trailed further at 61%. Nationalist Congress Party (NCP)
was the party which focused the most on women voters and was the pioneer
behind the women empowerment scheme and that explains them leading in
this metric.

In India, primarly in state assembly elections, a mix of parties
compete, some naitonal parties like Bhatartiya Janata Party and the
Indian National Congress while many local and hyperlocal parties with
deeper community roots. The fact that smaller parties won in high female
turnout constituencies suggests these parties were better in mobilizing
women voters, mainly due to its direct access, grassroot presence.

## Average Female Voter Turnout vs Party

``` r
party_colors <- c(
  "Bharatiya Janata Party" = "darkorange",
  "Nationalist Congress Party" = "pink",
  "Shiv Sena" = "orange",
  "Indian National Congress" = "skyblue",
  "Nationalist Congress Party- Sharadchandra Pawar" = "darkblue",        
  "Shiv Sena (Uddhav Balasaheb Thackeray)" = "salmon", 
  "Communist Party of India  (Marxist)"   = "red",  
"Peasants And Workers Party of India"    = "red4", "Jan Surajya Shakti" = "magenta", "Rashtriya Samaj Paksha" = "yellow", "Rajarshi Shahu Vikas Aghadi" = "indianred1", "All India Majlis-E-Ittehadul Muslimeen"= "darkgreen", "Rashtriya Yuva Swabhiman Party" = "royalblue4", "Samajwadi Party" = "tomato"
)                       #https://www.nceas.ucsb.edu/sites/default/files/2020-04/colorPaletteCheatsheet.pdf
            #tried to model colors as authentically as possible https://en.wikipedia.org/wiki/Maha_Yuti https://en.wikipedia.org/wiki/Maha_Vikas_Aghadi
default_color <- "grey" #color for parties which are not mentioned above 

party_female_turnout <- party_female_turnout %>% mutate( Fill_Color = ifelse(Party %in% names(party_colors),party_colors[Party],default_color)) #assigning color to parties

ggplot(party_female_turnout, aes(x = reorder(Party, Avg_Female_Turnout), y = Avg_Female_Turnout, fill = Fill_Color)) +
  geom_col() +
  coord_flip() +
  scale_fill_identity() +   #helps in filling the colors provided by partylines
  labs(
    title = "Avg. Female Turnout in Winning Constituencies by Party",
    x = "Party",
    y = "Average Female Turnout Rate"
  ) +
  theme_grey()
```

![](README_files/figure-gfm/party_plot-1.png)<!-- -->

## Alliance-wise Summary

Further on I divide this analysis from a party level basis to an
alliance level analysis standing, below I have categorised the two major
alliances

``` r
merged_data_alliance <- merged_data %>% mutate(Alliance = case_when( Party %in% c("Bharatiya Janata Party", "Shiv Sena", "Nationalist Congress Party","Jan Surajya Shakti","Rashtriya Samaj Paksha","Rajarshi Shahu Vikas Aghadi","Rashtriya Yuva Swabhiman Party","Independent") ~ "Mahayuti",
Party %in% c("Indian National Congress", "Shiv Sena (Uddhav Balasaheb Thackeray)", "Nationalist Congress Party- Sharadchandra Pawar","Peasants And Workers Party of India","Communist Party of India  (Marxist)","Samajwadi Party") ~ "MVA",
TRUE ~ "Other"))                  #created a partwise alliance list of government and opposition

alliance_female_turnout <- merged_data_alliance %>%
  filter(Alliance != "Other") %>%
  group_by(Alliance) %>%          #alliance wise female turnout rate for better insights on whether the incubments benefited
  summarise(
    Constituency_Wins = n(),
    Avg_Female_Turnout = mean(Female_Turnout_Rate, na.rm = TRUE),
    Median_Female_Turnout = median(Female_Turnout_Rate, na.rm = TRUE)
  )
knitr::kable(alliance_female_turnout, caption = "Female Turnout Summary by Alliance")
```

| Alliance | Constituency_Wins | Avg_Female_Turnout | Median_Female_Turnout |
|:---------|------------------:|-------------------:|----------------------:|
| MVA      |                50 |          0.6361746 |             0.6251066 |
| Mahayuti |               237 |          0.6588227 |             0.6724619 |

Female Turnout Summary by Alliance

The analysis of female voter turnout by political alliance reveals a
notable difference between the constituencies won by the ruling Mahayuti
alliance and those won by the opposition MVA. On average, Mahayuti’s
winning constituencies recorded a higher female turnout rate of 65.9%,
compared to 63.6% for MVA. The median turnout further underscores this
pattern, with Mahayuti at 67.2% versus MVA’s 62.5%. This suggests that
Mahayuti not only won more seats (237 compared to MVA’s 50) but also did
so in constituencies with greater female electoral engagement. In the
context of the 2024 Assembly elections especially following the rollout
of the Laadki Bahin Yojana, a targeted cash transfer scheme for women
the data appears to support the hypothesis that the ruling alliance
benefited disproportionately from female voter mobilization. The
consistently higher female turnout in Mahayuti held constituencies hints
at the scheme’s possible resonance with women voters and its role in
shaping electoral outcomes. Not only did Mahayuti win a much larger
share of the assembly, but their victories came in districts with
stronger female electoral engagement.

In the American context, we mention suburban women being critical swing
voters. Similarly, in Indian state elections, women voters have become a
crucial part especially in rural and semi urban areas where government
welfare schemes directly affect household budgets. In this case,
Mahayuti had introduced a direct cash transfer scheme for women before
election. The data suggests that the scheme may have helped the alliance
secure support from women voters as is shown by their success in areas
with higher female turnout.

## Average Female Turnout Rate by Alliance

``` r
ggplot(alliance_female_turnout, aes(x = Alliance, y = Avg_Female_Turnout, fill = Alliance)) + geom_col(width = 0.6) + labs(
    title = "Avg. Female Turnout Rate by Alliance",
    x = "Alliance",
    y = "Avg. Female Turnout"
  ) + scale_fill_manual(values = c("Mahayuti" = "orange", "MVA" = "skyblue")) +
  theme_grey()
```

![](README_files/figure-gfm/alliance_plot-1.png)<!-- -->

## Female vs Male turnout

In this table below I have calculated the turnout gap betweent male and
female voter turnouts. I define the turnout gap as the difference
between female turnout and male turnout.

``` r
turnout_gender_comparison <- gender_voter %>%
  mutate(Female_Turnout = `Voters Female` / `Electors Female`,Male_Turnout = `Voters Male` / `Electors Male`,
  Turnout_Gap = Female_Turnout - Male_Turnout) %>%  #again did the indentation manually instead of going through styler
  select(`AC No`, `AC Name`, Female_Turnout, Male_Turnout, Turnout_Gap) %>%
  arrange(desc(Turnout_Gap)) %>%    # this is to compare which constituencies have more female turnout than male turnout which I feel is a better measure to test my hypothesis
  as_tibble()
knitr::kable(
  dplyr::bind_rows(
    dplyr::slice_head(turnout_gender_comparison, n = 5), # the entire table was a lot bigger so I choose to only have top 5 and bottom 5
    dplyr::slice_tail(turnout_gender_comparison, n = 5)                     #https://haozhu233.github.io/kableExtra/awesome_table_in_html.html
  ),
  digits = 3,
  caption = "Top and Bottom 5 Constituencies: Female vs. Male Turnout Gap"
)
```

| AC No | AC Name            | Female_Turnout | Male_Turnout | Turnout_Gap |
|------:|:-------------------|---------------:|-------------:|------------:|
|   187 | COLABA             |          0.474 |        0.422 |       0.052 |
|   137 | BHIWANDI EAST      |          0.540 |        0.491 |       0.050 |
|   150 | AIROLI             |          0.562 |        0.523 |       0.039 |
|   128 | DAHANU             |          0.751 |        0.716 |       0.035 |
|   136 | BHIWANDI WEST      |          0.563 |        0.530 |       0.034 |
|   196 | AMBEGAON           |          0.673 |        0.736 |      -0.063 |
|    39 | TEOSA              |          0.647 |        0.710 |      -0.063 |
|    40 | DARYAPUR           |          0.635 |        0.700 |      -0.064 |
|    42 | ACHALPUR           |          0.687 |        0.753 |      -0.066 |
|    36 | DHAMANGAON RAILWAY |          0.664 |        0.731 |      -0.067 |

Top and Bottom 5 Constituencies: Female vs. Male Turnout Gap

An examination of constituency level voter turnout reveals that while
female participation has increased across Maharashtra, male turnout
still exceeds female turnout in a majority of constituencies. Of the 288
constituencies analyzed, only a small fraction (approximately 50)
witnessed a positive gender gap, meaning female turnout surpassed male
turnout. The highest such gaps were recorded in urban or semi-urban
constituencies like Colaba (+5.2%), Bhiwandi East (+5.0%), and Airoli
(+3.9%), suggesting stronger female mobilization in some metropolitan
pockets possibly due to better outreach, higher awareness, or
programmatic incentives. However, the overwhelming majority of seats
(over 200) still exhibit a negative gender gap, with male turnout
consistently higher some by margins exceeding 6 percentage points,
especially in regions like Amravati, Ratnagiri, Pune rural, and
Vidarbha. This persistent gender turnout imbalance, particularly in
rural and economically backward belts, highlights the continuing
barriers to female political participation and raises questions about
the reach and impact of mobilization schemes like Laadki Bahin Yojana.

The table shows that in only a small minority of Maharashtra’s 288
constituencies did women outvote men and even then there is just a small
margin of 5%. This clearly shows that in India this is still a
developing trend. While the overall gender gap has narrowed on a country
level, it persists in few regions.

## Party wise wins in constituencies where Female turnout was more than male turnout

``` r
positive_gap <- turnout_gender_comparison %>%  #only those constituencies where female turnout was more than male
  filter(Female_Turnout > Male_Turnout) 

positive_gap_with_party <- positive_gap %>%
  left_join(top_party, by = "AC No")
party_wins_positive_gap <- positive_gap_with_party %>% group_by(Party) %>% summarise(Seats_Won = n()) %>%arrange(desc(Seats_Won))
                          #party wise wins in constituencies with more female voter turnout rate than males
#knitr::kable(
  #party_wins_positive_gap,
  #caption = "Party-wise Wins in Constituencies Where Female Turnout Exceeded Male Turnout"       
#)        #intiailly had a table then thought plot would be best on advice from Dr Jean
    
ggplot(party_wins_positive_gap, aes(x = reorder(Party, Seats_Won), y = Seats_Won, fill = Party)) +
  geom_col(show.legend = FALSE) +
  coord_flip() +
  scale_fill_grey(start = 0.3, end = 0.3) +  # Greyscale fill, I had initially set end to be 0.8 but after comments from instructor I got it changed
  labs(
    title = "Party-wise Wins with positive Female turnout",
    x = "Party",
    y = "Number of Seats Won"
  ) +
  theme_grey()
```

![](README_files/figure-gfm/party%20wins%20in%20more%20female%20turnout-1.png)<!-- -->

In the 50 constituencies where female voting turnout exceeded men, the
ruling party’s alliance seems to have an upper hand in winning the seat.
The BJP which won 132 seats won 23 out of the 50 seats in such
constituencies. It is then followed by the Shiv Sena faction with around
8-9 seats and then followed by INC, NCP and NCP(SP). This could be
explained by the “Laadki Bahin Yojana” a direct cash transfer scheme for
women launched right at the onset of elections by the ruling coliation.

## Conclusion

Among the 50 constituencies where female turnout exceeded male turnout,
the Bharatiya Janata Party (BJP) secured the highest number of wins (23
seats), followed by Shiv Sena (9) and Shiv Sena (UBT) (8).  
\> This indicates that the BJP and its alliance partners (including
Eknath Shinde’s Shiv Sena faction and Nationalist Congress Party led by
Ajit Pawar) benefited the most electorally in areas where women were
more politically active than men. Was the women empowerment scheme in
favour of the ruling alliance? The data suggests yes constituencies with
higher female turnout did not disproportionately favor opposition
parties; instead, they largely aligned with the ruling Mahayuti alliance
(BJP + Shinde Sena + NCP-Ajit Pawar).  
\> This supports the hypothesis that government schemes aimed at women
such as financial transfers, gas cylinders, or welfare support may have
positively influenced women voters in favor of the ruling coalition.

## Reflection

My major challenge was finding a suitable dataset intially, I had
planned on doing a study on how family structure across races impact
child’s IQ skills for which I was going to use CPS IPUMS dataset, I had
almost cleaned and started working on it (shown it to Professor) but I
faced a major roadblock with github not accepting files above 100mbs and
my .dat file was 1.1 GB.  
I tried switching to GITHUB large files but even that also had a limit
of 1 GB free storage and hence I decided on giving up that exploit, I
started exploring Kaggle and found interesting Indian Politics related
datasets, one among which I finally selected for my final project. One
of my most difficult task was getting rid of the .dat file that I had
commited in my github reposritory it was a different task altogether
which took a lot of my time to remove the large file and use force push
to recover my repository.
(<https://chatgpt.com/share/6878956d-c9f4-8009-8bca-55df23b32b8a>) AI
Log for the same.

The subjects and abilities covered in class were closely related to this
final project. I was able to create a clean and repeatable project in
week one thanks to the introduction to R Markdown and the Git workflow.
I made sure my work was moved from my locally saved folder to GitHub by
using version controlled commits, YAML, and clearly labeled coding
chunks. The foundation of my project’s data visualisation was ggplot2,
which we covered in the same week. I used the skills I learned in class
to create multiple plots. Following the instructors’ comments on my
project, I used grescale palettes, axis formatting, and legend
placement. Using functions like mutate(), filter(), select(), and the
%\>% pipeline, I have also demonstrated data transformation. The
tidyverse functions that were essential to my whole data pipeline
methodology. The data tidying and import techniques I learned in week
two were extremely important. I loaded all three CSV files using
read_csv() and relied on structured naming for greater clarity. In order
to match constituency wise female voter turnout with winning party
results a critical component of my analysis I was able to combine these
datasets using left_join(), as discussed in the Joins and scripts
session. He The focus on visual communication in week two encouraged me
to make deliberate stylistic decisions, such as cleaning axis labels for
readability, assigning party specific colors to resemble real world
affiliations, and using a greyscale gradient to reflect turnout levels.
These decisions directly resulted in plots that were easier to
understand and more engaging. Week 3: The concept of essential to my
whole data pipeline methodology. Modulearizing code with functions was a
game changer, as were the data tidying and import skills learned in week
two. To make the workflow more streamlined and expandable, I developed
reusable custom functions like extract_winners() and
compute_female_turnout(). This improved readability and debugging in
addition to making my code unrepeatable. I was able to clean up raw
percentage strings like “65%” and transform them into useful numeric
formats with the aid of the string manipulation module (regex and
gsub()). It would have been impossible to calculate turnout accurately
without that. Finally, I used the cut() function to classify female
turnout rates into quantiles (Low, Medium, High, and Very High) based on
factor based classification techniques. Using the ability I learned in
the last transformation module, I was able to structure the turnout
distribution into digestible segments for analysis and visualization.

## Scope for Future work

An interesting urban vs rural and urban vs semi-urban classification
would be really insightful and can help gain more insights in this
research problem. I was looking into something of this sorts but could
not do it due to data limitations, there was no urban vs semi-urban vs
rural classification assembly constituency wise.

## References

1.  <https://www.kaggle.com/datasets/vishwajeetmjadhav/maharashtra-assembly-election-2024-result-dataset?select=male_female_voter_election_result.csv>
    <br>
2.  <https://www.nceas.ucsb.edu/sites/default/files/2020-04/colorPaletteCheatsheet.pdf>
    <br>
3.  <https://stackoverflow.com/questions/10664662/how-to-test-when-condition-returns-numeric0-in-r/10665418>
    <br>
4.  <https://stackoverflow.com/questions/79630840/how-do-i-label-averages-row-without-wrecking-my-kable>
    <br>
5.  <https://www.thehindu.com/opinion/op-ed/maharashtras-populist-gamble-with-the-ladki-bahin-scheme/article68724617.ece>
    <br>
6.  <https://timesofindia.indiatimes.com/city/nagpur/ladki-bahin-yojana-key-to-mahayutis-electoral-victory-in-maharashtra/articleshow/115501083.cms>
    <br>
7.  <https://www.thehindu.com/opinion/op-ed/do-new-schemes-ahead-of-elections-amount-to-voter-bribes/article68923674.ece>
    <br>
8.  <https://www.hindustantimes.com/india-news/welfare-plan-led-by-ladki-bahin-affected-poll-results-101732388299673.html>
    <br>
9.  <https://ggplot2.tidyverse.org/reference/ggtheme.html> <br>
10. <https://cran.r-project.org/web/packages/kableExtra/vignettes/awesome_table_in_html.html>
    <br>
11. <https://chatgpt.com/share/6878956d-c9f4-8009-8bca-55df23b32b8a>
    <br>
12. <https://stackoverflow.com/questions/2100907/how-can-i-remove-delete-a-large-file-from-the-commit-history-in-the-git-reposito>
13. <https://stackoverflow.com/questions/60855101/calculate-tf-idf-for-a-data-frame-of-documents>
    <br>
14. <https://stackoverflow.com/questions/58216384/issue-with-filtering-within-a-function-in-r>
    <br>
15. <https://stackoverflow.com/questions/70642322/how-to-use-mutate-function-in-r>
    <br>
16. <https://www.nceas.ucsb.edu/sites/default/files/2020-04/colorPaletteCheatsheet.pdf>
    <br>
