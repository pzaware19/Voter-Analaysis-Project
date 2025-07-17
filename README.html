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
- [Constituencies where Female turnout exceeded male
  turnout](#constituencies-where-female-turnout-exceeded-male-turnout)
- [Party wise wins in constituencies where Female turnout was more than
  male
  turnout](#party-wise-wins-in-constituencies-where-female-turnout-was-more-than-male-turnout)
- [Conclusion](#conclusion)
- [Reflection](#reflection)
- [Refernces](#refernces)

## Project Description

Maharashtra is a state in India which happens to be the highest
GSDP(Gross State Development Product) state amongst all the Indian
states. India has a state legislature and a central or national
legislature. The elections to Maharashtra State Legislative Assembly
were held in November 2024. Now an alliance named ‘Mahayuti’ comprising
of Bharatiya Janata Party, Nationalist Congress Party, Shiv Sena and
other minor parties were the incumbents prior to election, while another
alliance named ‘MVA’ comprising of Indian National Congress, Nationalist
Congress Party- Sharadchandra Pawar, Shiv Sena (Uddhav Balasaheb
Thackeray) and few other minor parties were in opposition. In the build
up to 2024 Assembly elections the ruling alliance announced a Direct
bank transfer women empowerment scheme named ‘Laadki Bahin Yojana’. In
the build up to elections I had written an opinion in one of India’s
premier newspaper the link is attached
here(<https://www.thehindu.com/opinion/op-ed/maharashtras-populist-gamble-with-the-ladki-bahin-scheme/article68724617.ece>).
Now, political pundits argue that this scheme proved to be a gamechanger
as female voters voted in the favor of Mahayuti. Hence my hypothesis

> **Which party benefited the most due to female voters, was the women
> empowerment scheme in favour of the ruling alliance?**

## Data Import

I have analysed dataset which comprises mainly of three different
datafiles, first being the assembly wise datafile, second being the
election result data which helped me identify which party won in which
constituency seat nad last was the electorate and voter roll
composition. Kaggle helped me with getting this data
(<https://www.kaggle.com/datasets/vishwajeetmjadhav/maharashtra-assembly-election-2024-result-dataset?select=male_female_voter_election_result.csv>)

## Function Definitions

In this I have defined some custom functions, one function to generate
female voter turnout that will ease my future work instead of manually
coding every single block and calculating it, I have defined a function
to do the work. Another function is to extrat the winning candidates and
winning parties by every constituency and lastly a function that will
assign quantiles to generate a distribution

``` r
compute_female_turnout <- function(df) {df %>% mutate( Total_Percentage = as.numeric(gsub("%", "", `Total Percentage`)), #function to generate female voter turnout
Female_Turnout_Rate = `Voters Female` / `Electors Female`) #I am using `` because these column names have space in the dataframe
}

extract_winners <- function(results_df) {results_df %>% group_by(`AC No`) %>% arrange(desc(`Total Votes`)) %>% slice(1) %>% ungroup() %>% select(`AC No`, Party, `Total Votes`)} #function written to get the winnwers name by every constituency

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
    )                                      #function that assigns quantiles and creates a new factor column with the quantile categories 
  return(df)
}
```

## Data Cleaning and Transformation

This is the data cleaning chunk where several inputs are given to custom
functions and I generate a table which gives me the Female turnout rate
for every constituency across Maharashtra.

``` r
gender_voter <- compute_female_turnout(gender_voter) #giving input to our earlier custom function to generate female voter turnout rate for each constituency
female_turnout_table <- gender_voter %>% select(`AC No`, `AC Name`, Female_Turnout_Rate) %>% arrange(desc(Female_Turnout_Rate)) %>% as_tibble() #keeping only select columns and then arranging by descending order of female turnout rate
knitr::kable(female_turnout_table) #I had asked open AI about help to cleanly document my tables for this project report purpose, it suggested kable function
```

| AC No | AC Name                    | Female_Turnout_Rate |
|------:|:---------------------------|--------------------:|
|   275 | KARVIR                     |           0.8367502 |
|   273 | KAGAL                      |           0.8147768 |
|    74 | CHIMUR                     |           0.8089480 |
|    73 | BRAHMAPURI                 |           0.7966849 |
|   104 | SILLOD                     |           0.7940754 |
|     4 | NAWAPUR                    |           0.7897882 |
|   221 | NEVASA                     |           0.7832774 |
|   277 | SHAHUWADI                  |           0.7813635 |
|   272 | RADHANAGARI                |           0.7741401 |
|   253 | SANGOLE                    |           0.7741069 |
|   284 | SHIRALA                    |           0.7737574 |
|   129 | VIKRAMGAD                  |           0.7727261 |
|   285 | PALUS - KADEGAON           |           0.7715586 |
|   103 | BHOKARDAN                  |           0.7629362 |
|   280 | SHIROL                     |           0.7625041 |
|   257 | KOREGAON                   |           0.7618506 |
|   117 | KALWAN                     |           0.7613133 |
|   190 | URAN                       |           0.7588047 |
|   110 | PAITHAN                    |           0.7576309 |
|   200 | INDAPUR                    |           0.7574401 |
|   122 | DINDORI                    |           0.7566113 |
|    67 | ARMORI                     |           0.7557968 |
|   100 | GHANSAWANGI                |           0.7554289 |
|   192 | ALIBAG                     |           0.7553730 |
|   271 | CHANDGAD                   |           0.7546726 |
|   260 | KARAD SOUTH                |           0.7519017 |
|   128 | DAHANU                     |           0.7508214 |
|   274 | KOLHAPUR SOUTH             |           0.7504440 |
|    26 | KHAMGAON                   |           0.7491654 |
|   118 | CHANDVAD                   |           0.7486319 |
|    85 | BHOKAR                     |           0.7485096 |
|   218 | SHIRDI                     |           0.7463207 |
|   127 | IGATPURI                   |           0.7457471 |
|    88 | LOHA                       |           0.7443568 |
|   278 | HATKANANGLE                |           0.7439542 |
|    68 | GADCHIROLI                 |           0.7435227 |
|    76 | WANI                       |           0.7423135 |
|   119 | YEVLA                      |           0.7422443 |
|   112 | VAIJAPUR                   |           0.7414343 |
|   245 | MADHA                      |           0.7408380 |
|    79 | DIGRAS                     |           0.7378689 |
|   189 | KARJAT                     |           0.7354778 |
|    95 | JINTUR                     |           0.7350682 |
|   223 | RAHURI                     |           0.7346163 |
|   287 | TASGAON - KAVATHE MAHANKAL |           0.7330703 |
|   217 | SANGAMNER                  |           0.7328464 |
|    60 | TUMSAR                     |           0.7323544 |
|   227 | KARJAT JAMKHED             |           0.7319982 |
|   102 | BADNAPUR                   |           0.7317870 |
|   259 | KARAD NORTH                |           0.7317303 |
|   283 | ISLAMPUR                   |           0.7311645 |
|    92 | BASMATH                    |           0.7310432 |
|    11 | RAVER                      |           0.7310085 |
|   233 | PARLI                      |           0.7301540 |
|   120 | SINNAR                     |           0.7285829 |
|   111 | GANGAPUR                   |           0.7267720 |
|    89 | NAIGAON                    |           0.7264846 |
|    66 | AMGAON                     |           0.7245802 |
|   261 | PATAN                      |           0.7242897 |
|    27 | JALGAON (JAMOD)            |           0.7226575 |
|    93 | KALAMNURI                  |           0.7226467 |
|    69 | AHERI                      |           0.7223983 |
|    41 | MELGHAT                    |           0.7215937 |
|   121 | NIPHAD                     |           0.7213586 |
|   204 | MAVAL                      |           0.7211734 |
|   231 | ASHTI                      |           0.7186424 |
|   199 | DAUND                      |           0.7178005 |
|   226 | SHRIGONDA                  |           0.7177968 |
|    70 | RAJURA                     |           0.7174881 |
|   228 | GEORAI                     |           0.7174711 |
|    97 | GANGAKHED                  |           0.7167076 |
|    77 | RALEGAON                   |           0.7167021 |
|    23 | CHIKHLI                    |           0.7159802 |
|   246 | BARSHI                     |           0.7157657 |
|   288 | JAT                        |           0.7133378 |
|   258 | MAN                        |           0.7119496 |
|     1 | AKKALKUWA                  |           0.7100974 |
|   191 | PEN                        |           0.7096734 |
|   106 | PHULAMBRI                  |           0.7094917 |
|    80 | ARNI                       |           0.7076192 |
|    83 | KINWAT                     |           0.7064180 |
|   130 | PALGHAR                    |           0.7062114 |
|   286 | KHANAPUR                   |           0.7051287 |
|    84 | HADGAON                    |           0.7042513 |
|    91 | MUKHED                     |           0.7023386 |
|   216 | AKOLE                      |           0.7006402 |
|    21 | MALKAPUR                   |           0.7005552 |
|    62 | SAKOLI                     |           0.7005062 |
|    33 | RISOD                      |           0.6998780 |
|    19 | JAMNER                     |           0.6997074 |
|    20 | MUKTAINAGAR                |           0.6987987 |
|    65 | GONDIYA                    |           0.6987075 |
|    24 | SINDKHED RAJA              |           0.6981275 |
|    59 | RAMTEK                     |           0.6980940 |
|   134 | BHIWANDI RURAL             |           0.6979524 |
|    63 | ARJUNI MORGAON             |           0.6969907 |
|    43 | MORSHI                     |           0.6967196 |
|     6 | DHULE RURAL                |           0.6963685 |
|   113 | NANDGAON                   |           0.6956194 |
|    98 | PATHRI                     |           0.6937964 |
|   269 | KUDAL                      |           0.6934472 |
|   219 | KOPARGAON                  |           0.6932867 |
|    72 | BALLARPUR                  |           0.6906518 |
|   270 | SAWANTWADI                 |           0.6901104 |
|   194 | MAHAD                      |           0.6900056 |
|   255 | PHALTAN                    |           0.6898529 |
|    44 | ARVI                       |           0.6896526 |
|   201 | BARAMATI                   |           0.6894735 |
|    99 | PARTUR                     |           0.6890268 |
|   234 | LATUR RURAL                |           0.6885202 |
|    51 | UMRED                      |           0.6883806 |
|   279 | ICHALKARANJI               |           0.6883696 |
|    42 | ACHALPUR                   |           0.6872963 |
|   243 | PARANDA                    |           0.6863114 |
|    25 | MEHKAR                     |           0.6859010 |
|   239 | AUSA                       |           0.6856677 |
|    18 | PACHORA                    |           0.6851227 |
|    75 | WARORA                     |           0.6845611 |
|   220 | SHRIRAMPUR                 |           0.6844744 |
|   236 | AHMADPUR                   |           0.6842425 |
|    16 | ERANDOL                    |           0.6838976 |
|     2 | SHAHADA                    |           0.6836498 |
|   252 | PANDHARPUR                 |           0.6833211 |
|    14 | JALGAON RURAL              |           0.6821086 |
|   105 | KANNAD                     |           0.6816170 |
|    29 | BALAPUR                    |           0.6816042 |
|   131 | BOISAR                     |           0.6815133 |
|    48 | KATOL                      |           0.6813058 |
|    46 | HINGANGHAT                 |           0.6811772 |
|   135 | SHAHAPUR                   |           0.6804754 |
|   114 | MALEGAON CENTRAL           |           0.6802604 |
|    82 | UMARKHED                   |           0.6796650 |
|   222 | SHEVGAON                   |           0.6795163 |
|   224 | PARNER                     |           0.6780255 |
|   247 | MOHOL                      |           0.6766101 |
|   198 | SHIRUR                     |           0.6746093 |
|   115 | MALEGAON OUTER             |           0.6733781 |
|   196 | AMBEGAON                   |           0.6730567 |
|    94 | HINGOLI                    |           0.6724619 |
|   244 | KARMALA                    |           0.6722191 |
|   237 | UDGIR                      |           0.6721678 |
|   265 | CHIPLUN                    |           0.6712990 |
|     3 | NANDURBAR                  |           0.6710607 |
|   116 | BAGLAN                     |           0.6698723 |
|    49 | SAVNER                     |           0.6678741 |
|   254 | MALSHIRAS                  |           0.6671847 |
|   268 | KANKAVLI                   |           0.6654198 |
|    45 | DEOLI                      |           0.6652017 |
|   203 | BHOR                       |           0.6642143 |
|   195 | JUNNAR                     |           0.6638401 |
|    36 | DHAMANGAON RAILWAY         |           0.6637006 |
|    61 | BHANDARA                   |           0.6629272 |
|   229 | MAJALGAON                  |           0.6627181 |
|   241 | TULJAPUR                   |           0.6623417 |
|   139 | MURBAD                     |           0.6618212 |
|    10 | CHOPDA                     |           0.6617068 |
|   263 | DAPOLI                     |           0.6586307 |
|    28 | AKOT                       |           0.6568274 |
|   197 | KHED ALANDI                |           0.6564639 |
|   238 | NILANGA                    |           0.6555712 |
|    81 | PUSAD                      |           0.6545559 |
|   256 | WAI                        |           0.6531092 |
|    15 | AMALNER                    |           0.6525149 |
|     9 | SHIRPUR                    |           0.6519602 |
|     8 | SINDKHEDA                  |           0.6503503 |
|   250 | AKKALKOT                   |           0.6479377 |
|     5 | SAKRI                      |           0.6476170 |
|    39 | TEOSA                      |           0.6470082 |
|    34 | WASHIM                     |           0.6441803 |
|    64 | TIRORA                     |           0.6429766 |
|   281 | MIRAJ                      |           0.6426381 |
|    96 | PARBHANI                   |           0.6419180 |
|    47 | WARDHA                     |           0.6403152 |
|   101 | JALNA                      |           0.6392806 |
|    32 | MURTIZAPUR                 |           0.6390236 |
|    35 | KARANJA                    |           0.6375395 |
|   266 | RATNAGIRI                  |           0.6364758 |
|    40 | DARYAPUR                   |           0.6354551 |
|   276 | KOLHAPUR NORTH             |           0.6347210 |
|    58 | KAMTHI                     |           0.6266200 |
|   207 | BHOSARI                    |           0.6262462 |
|   242 | OSMANABAD                  |           0.6261694 |
|   157 | BHANDUP WEST               |           0.6245235 |
|   264 | GUHAGAR                    |           0.6240438 |
|   267 | RAJAPUR                    |           0.6234567 |
|   240 | UMARGA                     |           0.6233671 |
|    90 | DEGLUR                     |           0.6228496 |
|   232 | KAIJ                       |           0.6226767 |
|   235 | LATUR CITY                 |           0.6223647 |
|   262 | SATARA                     |           0.6222454 |
|    87 | NANDED SOUTH               |           0.6218353 |
|   126 | DEOLALI                    |           0.6211550 |
|   225 | AHMEDNAGAR CITY            |           0.6203946 |
|    78 | YAVATMAL                   |           0.6197283 |
|    22 | BULDHANA                   |           0.6196237 |
|    17 | CHALISGAON                 |           0.6192966 |
|   282 | SANGLI                     |           0.6177607 |
|   133 | VASAI                      |           0.6159070 |
|   152 | BORIVALI                   |           0.6146737 |
|   230 | BEED                       |           0.6094160 |
|   148 | THANE                      |           0.6082175 |
|   155 | MULUND                     |           0.6071048 |
|   147 | KOPRI - PACHPAKHADI        |           0.6049224 |
|   193 | SHRIVARDHAN                |           0.6038872 |
|   154 | MAGATHANE                  |           0.6003632 |
|   169 | GHATKOPAR WEST             |           0.5995725 |
|   108 | AURANGABAD WEST            |           0.5994397 |
|   202 | PURANDAR                   |           0.5982967 |
|    50 | HINGNA                     |           0.5980804 |
|    31 | AKOLA EAST                 |           0.5976659 |
|   170 | GHATKOPAR EAST             |           0.5951358 |
|    86 | NANDED NORTH               |           0.5943060 |
|   158 | JOGESHWARI EAST            |           0.5914740 |
|   188 | PANVEL                     |           0.5912869 |
|     7 | DHULE CITY                 |           0.5910166 |
|   109 | AURANGABAD EAST            |           0.5898743 |
|   159 | DINDOSHI                   |           0.5883043 |
|   153 | DAHISAR                    |           0.5865152 |
|   166 | ANDHERI EAST               |           0.5854915 |
|    54 | NAGPUR EAST                |           0.5851113 |
|   181 | MAHIM                      |           0.5837625 |
|   205 | CHINCHWAD                  |           0.5830379 |
|   123 | NASHIK EAST                |           0.5817906 |
|   142 | KALYAN EAST                |           0.5815124 |
|   144 | KALYAN RURAL               |           0.5797847 |
|   161 | CHARKOP                    |           0.5788090 |
|   251 | SOLAPUR SOUTH              |           0.5764318 |
|   107 | AURANGABAD CENTRAL         |           0.5755643 |
|   132 | NALASOPARA                 |           0.5750344 |
|   211 | KHADAKWASALA               |           0.5720251 |
|   215 | KASBA PETH                 |           0.5715469 |
|   180 | WADALA                     |           0.5714286 |
|    57 | NAGPUR NORTH               |           0.5709379 |
|   156 | VIKHROLI                   |           0.5708864 |
|   167 | VILE PARLE                 |           0.5706188 |
|    12 | BHUSAWAL                   |           0.5687227 |
|   249 | SOLAPUR CITY CENTRAL       |           0.5664537 |
|   248 | SOLAPUR CITY NORTH         |           0.5662325 |
|    71 | CHANDRAPUR                 |           0.5657511 |
|   124 | NASHIK CENTRAL             |           0.5656185 |
|   136 | BHIWANDI WEST              |           0.5631922 |
|   212 | PARVATI                    |           0.5622626 |
|   183 | SHIVADI                    |           0.5621917 |
|   150 | AIROLI                     |           0.5617749 |
|    53 | NAGPUR SOUTH               |           0.5614972 |
|   125 | NASHIK WEST                |           0.5609478 |
|    37 | BADNERA                    |           0.5605379 |
|   163 | GOREGAON                   |           0.5601324 |
|    30 | AKOLA WEST                 |           0.5593490 |
|   151 | BELAPUR                    |           0.5576509 |
|   172 | ANUSHAKTI NAGAR            |           0.5569516 |
|   208 | VADGAON SHERI              |           0.5552495 |
|   162 | MALAD WEST                 |           0.5539377 |
|    56 | NAGPUR WEST                |           0.5531244 |
|   173 | CHEMBUR                    |           0.5522834 |
|   143 | DOMBIVALI                  |           0.5502277 |
|   160 | KANDIVALI EAST             |           0.5494540 |
|   182 | WORLI                      |           0.5489572 |
|    55 | NAGPUR CENTRAL             |           0.5484158 |
|   179 | SION KOLIWADA              |           0.5459472 |
|    13 | JALGAON CITY               |           0.5446307 |
|   168 | CHANDIVALI                 |           0.5441346 |
|   141 | ULHASNAGAR                 |           0.5431318 |
|    52 | NAGPUR SOUTH WEST          |           0.5428789 |
|   138 | KALYAN WEST                |           0.5426679 |
|   176 | VANDRE EAST                |           0.5415660 |
|    38 | AMRAVATI                   |           0.5408403 |
|   210 | KOTHRUD                    |           0.5403467 |
|   137 | BHIWANDI EAST              |           0.5401655 |
|   165 | ANDHERI WEST               |           0.5380981 |
|   174 | KURLA                      |           0.5370953 |
|   171 | MANKHURD SHIVAJI NAGAR     |           0.5360658 |
|   184 | BYCULLA                    |           0.5327089 |
|   175 | KALINA                     |           0.5296621 |
|   146 | OVALA - MAJIWADA           |           0.5258463 |
|   185 | MALABAR HILL               |           0.5235104 |
|   214 | PUNE CANTONMENT            |           0.5232310 |
|   149 | MUMBRA - KALWA             |           0.5230062 |
|   177 | VANDRE WEST                |           0.5224567 |
|   145 | MIRA BHAYANDAR             |           0.5207634 |
|   206 | PIMPRI                     |           0.5190651 |
|   164 | VERSOVA                    |           0.5173902 |
|   178 | DHARAVI                    |           0.5159043 |
|   209 | SHIVAJINAGAR               |           0.5154298 |
|   213 | HADAPSAR                   |           0.4985261 |
|   140 | AMBERNATH                  |           0.4882424 |
|   186 | MUMBADEVI                  |           0.4844939 |
|   187 | COLABA                     |           0.4738314 |

In the table genearted above we can clearly see the female turnout rate
in descending order of its value against the assembly constituencies.
One noteworthy thing is Karvir and Kagal happen to be in same locality
and they show higher female turnout another noteworthy thing that I
noticed was that urban constituencies majorly in Mumbai, Pune and the
cities show lower female voter turnout rates.

## Visualizing Female Turnout

I have generated a visualizing plot to visualise the female turnout
rate’s quantile classifcation

``` r
gender_voter <- assign_quantiles(gender_voter, "Female_Turnout_Rate", "Female_Turnout_Category")           #assinging the custom function quantiles to gender voter data

ggplot(gender_voter, aes(x = Female_Turnout_Rate, fill = Female_Turnout_Category)) +
  geom_histogram(bins = 20, color = "white", alpha = 0.8) +
  scale_fill_manual(
    values = c("Low" = "red", "Medium" = "yellow3", "High" = "darkgreen", "Very High" = "darkblue"),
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
right-skewed, with a concentration of constituencies in the higher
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

party_female_turnout <- merged_data %>% group_by(Party) %>%summarise(Constituency_Wins = n(), Avg_Female_Turnout = mean(Female_Turnout_Rate, na.rm = TRUE), Median_Female_Turnout = median(Female_Turnout_Rate, na.rm = TRUE)) %>% arrange(desc(Avg_Female_Turnout))
                              #arranging in descending order of partywise female voter turnout rate percentages 
knitr::kable(party_female_turnout, caption = "Female Turnout Summary by Winning Party")
```

| Party                                           | Constituency_Wins | Avg_Female_Turnout | Median_Female_Turnout |
|:------------------------------------------------|------------------:|-------------------:|----------------------:|
| Peasants And Workers Party of India             |                 1 |          0.7741069 |             0.7741069 |
| Jan Surajya Shakti                              |                 2 |          0.7626589 |             0.7626589 |
| Rajarshi Shahu Vikas Aghadi                     |                 1 |          0.7625041 |             0.7625041 |
| Communist Party of India (Marxist)              |                 1 |          0.7508214 |             0.7508214 |
| Rashtriya Samaj Paksha                          |                 1 |          0.7167076 |             0.7167076 |
| Independent                                     |                 2 |          0.7092564 |             0.7092564 |
| Nationalist Congress Party                      |                41 |          0.6822196 |             0.6898529 |
| All India Majlis-E-Ittehadul Muslimeen          |                 1 |          0.6802604 |             0.6802604 |
| Shiv Sena                                       |                57 |          0.6672981 |             0.6821086 |
| Nationalist Congress Party- Sharadchandra Pawar |                10 |          0.6640757 |             0.6744146 |
| Indian National Congress                        |                16 |          0.6479317 |             0.6534195 |
| Bharatiya Janata Party                          |               132 |          0.6450789 |             0.6511553 |
| Shiv Sena (Uddhav Balasaheb Thackeray)          |                20 |          0.6099953 |             0.6074206 |
| Rashtriya Yuva Swabhiman Party                  |                 1 |          0.5605379 |             0.5605379 |
| Samajwadi Party                                 |                 2 |          0.5381157 |             0.5381157 |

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

party_female_turnout <- party_female_turnout %>% mutate( Fill_Color = ifelse(Party %in% names(party_colors),party_colors[Party],default_color)) #assinging color to parties

ggplot(party_female_turnout, aes(x = reorder(Party, Avg_Female_Turnout), y = Avg_Female_Turnout, fill = Fill_Color)) +
  geom_col() +
  coord_flip() +
  scale_fill_identity() +      #helps in filling the colors provided by partylines
  labs(
    title = "Avg. Female Turnout in Winning Constituencies by Party",
    x = "Party",
    y = "Average Female Turnout Rate"
  ) +
  theme_minimal()
```

![](README_files/figure-gfm/party_plot-1.png)<!-- -->

## Alliance-wise Summary

Further on I divide this analysis from a party level basis to an
alliance level analysis standing, below I have categorised the two major
alliances

``` r
merged_data_alliance <- merged_data %>% mutate(Alliance = case_when( Party %in% c("Bharatiya Janata Party", "Shiv Sena", "Nationalist Congress Party","Jan Surajya Shakti","Rashtriya Samaj Paksha","Rajarshi Shahu Vikas Aghadi","Rashtriya Yuva Swabhiman Party","Independent") ~ "Mahayuti",
Party %in% c("Indian National Congress", "Shiv Sena (Uddhav Balasaheb Thackeray)", "Nationalist Congress Party- Sharadchandra Pawar","Peasants And Workers Party of India","Communist Party of India  (Marxist)","Samajwadi Party") ~ "MVA",
TRUE ~ "Other"))

alliance_female_turnout <- merged_data_alliance %>%
  filter(Alliance != "Other") %>%
  group_by(Alliance) %>%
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
consistently higher female turnout in Mahayuti-held constituencies hints
at the scheme’s possible resonance with women voters and its role in
shaping electoral outcomes.

## Average Female Turnout Rate by Alliance

``` r
ggplot(alliance_female_turnout, aes(x = Alliance, y = Avg_Female_Turnout, fill = Alliance)) + geom_col(width = 0.6) + labs(
    title = "Avg. Female Turnout Rate by Alliance",
    x = "Alliance",
    y = "Avg. Female Turnout"
  ) + scale_fill_manual(values = c("Mahayuti" = "orange", "MVA" = "skyblue")) +
  theme_minimal()
```

![](README_files/figure-gfm/alliance_plot-1.png)<!-- -->

## Female vs Male turnout

In this table below I have calculated the turnout gap betweent male and
female voter turnouts. I define the turnout gap as the difference
between female turnout and male turnout.

``` r
turnout_gender_comparison <- gender_voter %>%
  mutate(Female_Turnout = `Voters Female` / `Electors Female`,Male_Turnout = `Voters Male` / `Electors Male`,
  Turnout_Gap = Female_Turnout - Male_Turnout) %>%
  select(`AC No`, `AC Name`, Female_Turnout, Male_Turnout, Turnout_Gap) %>%
  arrange(desc(Turnout_Gap)) %>%        # this is to compare which constituencies have more female turnout than male turnout which I feel is a better measure to test my hypothesis
  as_tibble()
knitr::kable(turnout_gender_comparison, digits = 3, caption = "Constituency-wise Female vs. Male Turnout Gap")
```

| AC No | AC Name                    | Female_Turnout | Male_Turnout | Turnout_Gap |
|------:|:---------------------------|---------------:|-------------:|------------:|
|   187 | COLABA                     |          0.474 |        0.422 |       0.052 |
|   137 | BHIWANDI EAST              |          0.540 |        0.491 |       0.050 |
|   150 | AIROLI                     |          0.562 |        0.523 |       0.039 |
|   128 | DAHANU                     |          0.751 |        0.716 |       0.035 |
|   136 | BHIWANDI WEST              |          0.563 |        0.530 |       0.034 |
|   172 | ANUSHAKTI NAGAR            |          0.557 |        0.526 |       0.031 |
|   178 | DHARAVI                    |          0.516 |        0.488 |       0.028 |
|   168 | CHANDIVALI                 |          0.544 |        0.518 |       0.027 |
|   171 | MANKHURD SHIVAJI NAGAR     |          0.536 |        0.510 |       0.026 |
|   210 | KOTHRUD                    |          0.540 |        0.514 |       0.026 |
|   182 | WORLI                      |          0.549 |        0.524 |       0.025 |
|   207 | BHOSARI                    |          0.626 |        0.606 |       0.020 |
|   159 | DINDOSHI                   |          0.588 |        0.569 |       0.019 |
|   179 | SION KOLIWADA              |          0.546 |        0.527 |       0.019 |
|   177 | VANDRE WEST                |          0.522 |        0.505 |       0.017 |
|   183 | SHIVADI                    |          0.562 |        0.549 |       0.013 |
|   264 | GUHAGAR                    |          0.624 |        0.611 |       0.013 |
|   211 | KHADAKWASALA               |          0.572 |        0.559 |       0.013 |
|   154 | MAGATHANE                  |          0.600 |        0.588 |       0.013 |
|   147 | KOPRI - PACHPAKHADI        |          0.605 |        0.593 |       0.012 |
|   131 | BOISAR                     |          0.682 |        0.669 |       0.012 |
|   174 | KURLA                      |          0.537 |        0.527 |       0.010 |
|   240 | UMARGA                     |          0.623 |        0.613 |       0.010 |
|   271 | CHANDGAD                   |          0.755 |        0.745 |       0.010 |
|   151 | BELAPUR                    |          0.558 |        0.548 |       0.010 |
|   188 | PANVEL                     |          0.591 |        0.582 |       0.009 |
|   162 | MALAD WEST                 |          0.554 |        0.545 |       0.009 |
|   163 | GOREGAON                   |          0.560 |        0.553 |       0.007 |
|   145 | MIRA BHAYANDAR             |          0.521 |        0.514 |       0.006 |
|   153 | DAHISAR                    |          0.587 |        0.581 |       0.006 |
|   164 | VERSOVA                    |          0.517 |        0.512 |       0.006 |
|   175 | KALINA                     |          0.530 |        0.524 |       0.005 |
|   166 | ANDHERI EAST               |          0.585 |        0.580 |       0.005 |
|   173 | CHEMBUR                    |          0.552 |        0.547 |       0.005 |
|    17 | CHALISGAON                 |          0.619 |        0.614 |       0.005 |
|   184 | BYCULLA                    |          0.533 |        0.528 |       0.005 |
|   144 | KALYAN RURAL               |          0.580 |        0.577 |       0.003 |
|   160 | KANDIVALI EAST             |          0.549 |        0.546 |       0.003 |
|   146 | OVALA - MAJIWADA           |          0.526 |        0.523 |       0.003 |
|   149 | MUMBRA - KALWA             |          0.523 |        0.520 |       0.003 |
|   165 | ANDHERI WEST               |          0.538 |        0.535 |       0.003 |
|   206 | PIMPRI                     |          0.519 |        0.517 |       0.002 |
|   132 | NALASOPARA                 |          0.575 |        0.573 |       0.002 |
|   161 | CHARKOP                    |          0.579 |        0.577 |       0.002 |
|   133 | VASAI                      |          0.616 |        0.614 |       0.002 |
|   237 | UDGIR                      |          0.672 |        0.670 |       0.002 |
|    91 | MUKHED                     |          0.702 |        0.701 |       0.002 |
|   167 | VILE PARLE                 |          0.571 |        0.569 |       0.002 |
|   212 | PARVATI                    |          0.562 |        0.561 |       0.001 |
|    66 | AMGAON                     |          0.725 |        0.724 |       0.001 |
|   158 | JOGESHWARI EAST            |          0.591 |        0.592 |       0.000 |
|   169 | GHATKOPAR WEST             |          0.600 |        0.600 |      -0.001 |
|   170 | GHATKOPAR EAST             |          0.595 |        0.596 |      -0.001 |
|    50 | HINGNA                     |          0.598 |        0.600 |      -0.002 |
|   266 | RATNAGIRI                  |          0.636 |        0.638 |      -0.002 |
|   205 | CHINCHWAD                  |          0.583 |        0.585 |      -0.002 |
|     3 | NANDURBAR                  |          0.671 |        0.673 |      -0.002 |
|   140 | AMBERNATH                  |          0.488 |        0.491 |      -0.003 |
|   185 | MALABAR HILL               |          0.524 |        0.527 |      -0.004 |
|   238 | NILANGA                    |          0.656 |        0.659 |      -0.004 |
|   148 | THANE                      |          0.608 |        0.612 |      -0.004 |
|    18 | PACHORA                    |          0.685 |        0.689 |      -0.004 |
|   209 | SHIVAJINAGAR               |          0.515 |        0.519 |      -0.004 |
|   236 | AHMADPUR                   |          0.684 |        0.690 |      -0.005 |
|   186 | MUMBADEVI                  |          0.484 |        0.490 |      -0.006 |
|   239 | AUSA                       |          0.686 |        0.692 |      -0.006 |
|   141 | ULHASNAGAR                 |          0.543 |        0.549 |      -0.006 |
|    63 | ARJUNI MORGAON             |          0.697 |        0.703 |      -0.006 |
|     6 | DHULE RURAL                |          0.696 |        0.703 |      -0.006 |
|    52 | NAGPUR SOUTH WEST          |          0.543 |        0.549 |      -0.006 |
|    15 | AMALNER                    |          0.653 |        0.659 |      -0.007 |
|    33 | RISOD                      |          0.700 |        0.707 |      -0.007 |
|    25 | MEHKAR                     |          0.686 |        0.693 |      -0.007 |
|    16 | ERANDOL                    |          0.684 |        0.691 |      -0.007 |
|    24 | SINDKHED RAJA              |          0.698 |        0.706 |      -0.008 |
|    81 | PUSAD                      |          0.655 |        0.662 |      -0.008 |
|   115 | MALEGAON OUTER             |          0.673 |        0.681 |      -0.008 |
|   157 | BHANDUP WEST               |          0.625 |        0.633 |      -0.008 |
|    10 | CHOPDA                     |          0.662 |        0.670 |      -0.008 |
|    22 | BULDHANA                   |          0.620 |        0.628 |      -0.008 |
|   142 | KALYAN EAST                |          0.582 |        0.590 |      -0.009 |
|   123 | NASHIK EAST                |          0.582 |        0.591 |      -0.009 |
|   101 | JALNA                      |          0.639 |        0.648 |      -0.009 |
|    23 | CHIKHLI                    |          0.716 |        0.725 |      -0.009 |
|   204 | MAVAL                      |          0.721 |        0.730 |      -0.009 |
|   176 | VANDRE EAST                |          0.542 |        0.551 |      -0.009 |
|    13 | JALGAON CITY               |          0.545 |        0.554 |      -0.009 |
|    56 | NAGPUR WEST                |          0.553 |        0.563 |      -0.009 |
|   235 | LATUR CITY                 |          0.622 |        0.632 |      -0.010 |
|   156 | VIKHROLI                   |          0.571 |        0.581 |      -0.010 |
|   180 | WADALA                     |          0.571 |        0.582 |      -0.010 |
|     9 | SHIRPUR                    |          0.652 |        0.663 |      -0.011 |
|   274 | KOLHAPUR SOUTH             |          0.750 |        0.762 |      -0.011 |
|    19 | JAMNER                     |          0.700 |        0.711 |      -0.011 |
|    68 | GADCHIROLI                 |          0.744 |        0.755 |      -0.011 |
|     7 | DHULE CITY                 |          0.591 |        0.603 |      -0.012 |
|   125 | NASHIK WEST                |          0.561 |        0.573 |      -0.012 |
|   214 | PUNE CANTONMENT            |          0.523 |        0.535 |      -0.012 |
|   108 | AURANGABAD WEST            |          0.599 |        0.612 |      -0.012 |
|     1 | AKKALKUWA                  |          0.710 |        0.723 |      -0.013 |
|   181 | MAHIM                      |          0.584 |        0.597 |      -0.013 |
|   104 | SILLOD                     |          0.794 |        0.807 |      -0.013 |
|     2 | SHAHADA                    |          0.684 |        0.697 |      -0.013 |
|   208 | VADGAON SHERI              |          0.555 |        0.569 |      -0.014 |
|   129 | VIKRAMGAD                  |          0.773 |        0.786 |      -0.014 |
|   155 | MULUND                     |          0.607 |        0.621 |      -0.014 |
|   241 | TULJAPUR                   |          0.662 |        0.676 |      -0.014 |
|    72 | BALLARPUR                  |          0.691 |        0.705 |      -0.014 |
|    11 | RAVER                      |          0.731 |        0.746 |      -0.015 |
|   213 | HADAPSAR                   |          0.499 |        0.513 |      -0.015 |
|    88 | LOHA                       |          0.744 |        0.759 |      -0.015 |
|   286 | KHANAPUR                   |          0.705 |        0.720 |      -0.015 |
|     8 | SINDKHEDA                  |          0.650 |        0.666 |      -0.015 |
|   251 | SOLAPUR SOUTH              |          0.576 |        0.592 |      -0.015 |
|   258 | MAN                        |          0.712 |        0.727 |      -0.015 |
|    62 | SAKOLI                     |          0.701 |        0.716 |      -0.015 |
|    20 | MUKTAINAGAR                |          0.699 |        0.715 |      -0.016 |
|   253 | SANGOLE                    |          0.774 |        0.791 |      -0.017 |
|     5 | SAKRI                      |          0.648 |        0.664 |      -0.017 |
|   152 | BORIVALI                   |          0.615 |        0.631 |      -0.017 |
|   279 | ICHALKARANJI               |          0.688 |        0.705 |      -0.017 |
|   138 | KALYAN WEST                |          0.543 |        0.560 |      -0.017 |
|   277 | SHAHUWADI                  |          0.781 |        0.799 |      -0.017 |
|    53 | NAGPUR SOUTH               |          0.561 |        0.579 |      -0.017 |
|   272 | RADHANAGARI                |          0.774 |        0.791 |      -0.017 |
|    12 | BHUSAWAL                   |          0.569 |        0.586 |      -0.017 |
|    73 | BRAHMAPURI                 |          0.797 |        0.814 |      -0.018 |
|    94 | HINGOLI                    |          0.672 |        0.690 |      -0.018 |
|    54 | NAGPUR EAST                |          0.585 |        0.603 |      -0.018 |
|    90 | DEGLUR                     |          0.623 |        0.641 |      -0.018 |
|   229 | MAJALGAON                  |          0.663 |        0.681 |      -0.018 |
|    60 | TUMSAR                     |          0.732 |        0.751 |      -0.018 |
|   190 | URAN                       |          0.759 |        0.777 |      -0.018 |
|    64 | TIRORA                     |          0.643 |        0.661 |      -0.018 |
|   228 | GEORAI                     |          0.717 |        0.736 |      -0.019 |
|    70 | RAJURA                     |          0.717 |        0.736 |      -0.019 |
|    82 | UMARKHED                   |          0.680 |        0.699 |      -0.019 |
|   130 | PALGHAR                    |          0.706 |        0.725 |      -0.019 |
|    41 | MELGHAT                    |          0.722 |        0.741 |      -0.019 |
|    57 | NAGPUR NORTH               |          0.571 |        0.590 |      -0.019 |
|   193 | SHRIVARDHAN                |          0.604 |        0.624 |      -0.020 |
|   288 | JAT                        |          0.713 |        0.733 |      -0.020 |
|   234 | LATUR RURAL                |          0.689 |        0.709 |      -0.020 |
|   263 | DAPOLI                     |          0.659 |        0.679 |      -0.020 |
|   282 | SANGLI                     |          0.618 |        0.638 |      -0.020 |
|   103 | BHOKARDAN                  |          0.763 |        0.783 |      -0.020 |
|   223 | RAHURI                     |          0.735 |        0.755 |      -0.021 |
|   273 | KAGAL                      |          0.815 |        0.836 |      -0.021 |
|    74 | CHIMUR                     |          0.809 |        0.830 |      -0.021 |
|   111 | GANGAPUR                   |          0.727 |        0.748 |      -0.021 |
|   242 | OSMANABAD                  |          0.626 |        0.647 |      -0.021 |
|    21 | MALKAPUR                   |          0.701 |        0.722 |      -0.021 |
|    14 | JALGAON RURAL              |          0.682 |        0.704 |      -0.022 |
|    26 | KHAMGAON                   |          0.749 |        0.771 |      -0.022 |
|   105 | KANNAD                     |          0.682 |        0.704 |      -0.022 |
|   124 | NASHIK CENTRAL             |          0.566 |        0.588 |      -0.022 |
|   231 | ASHTI                      |          0.719 |        0.741 |      -0.022 |
|   260 | KARAD SOUTH                |          0.752 |        0.774 |      -0.022 |
|   116 | BAGLAN                     |          0.670 |        0.692 |      -0.022 |
|   243 | PARANDA                    |          0.686 |        0.709 |      -0.023 |
|   200 | INDAPUR                    |          0.757 |        0.780 |      -0.023 |
|   143 | DOMBIVALI                  |          0.550 |        0.573 |      -0.023 |
|    75 | WARORA                     |          0.685 |        0.707 |      -0.023 |
|   113 | NANDGAON                   |          0.696 |        0.719 |      -0.023 |
|   249 | SOLAPUR CITY CENTRAL       |          0.566 |        0.589 |      -0.023 |
|   252 | PANDHARPUR                 |          0.683 |        0.706 |      -0.023 |
|   218 | SHIRDI                     |          0.746 |        0.769 |      -0.023 |
|   202 | PURANDAR                   |          0.598 |        0.621 |      -0.023 |
|   232 | KAIJ                       |          0.623 |        0.646 |      -0.023 |
|    86 | NANDED NORTH               |          0.594 |        0.617 |      -0.023 |
|    34 | WASHIM                     |          0.644 |        0.668 |      -0.023 |
|   284 | SHIRALA                    |          0.774 |        0.797 |      -0.023 |
|    99 | PARTUR                     |          0.689 |        0.713 |      -0.023 |
|   139 | MURBAD                     |          0.662 |        0.685 |      -0.024 |
|   230 | BEED                       |          0.609 |        0.633 |      -0.024 |
|   106 | PHULAMBRI                  |          0.709 |        0.734 |      -0.024 |
|    27 | JALGAON (JAMOD)            |          0.723 |        0.747 |      -0.024 |
|   126 | DEOLALI                    |          0.621 |        0.646 |      -0.025 |
|   275 | KARVIR                     |          0.837 |        0.862 |      -0.025 |
|    65 | GONDIYA                    |          0.699 |        0.724 |      -0.025 |
|    83 | KINWAT                     |          0.706 |        0.732 |      -0.026 |
|    84 | HADGAON                    |          0.704 |        0.730 |      -0.026 |
|   203 | BHOR                       |          0.664 |        0.690 |      -0.026 |
|   262 | SATARA                     |          0.622 |        0.648 |      -0.026 |
|    93 | KALAMNURI                  |          0.723 |        0.749 |      -0.026 |
|    97 | GANGAKHED                  |          0.717 |        0.743 |      -0.026 |
|    89 | NAIGAON                    |          0.726 |        0.753 |      -0.027 |
|   222 | SHEVGAON                   |          0.680 |        0.707 |      -0.027 |
|    71 | CHANDRAPUR                 |          0.566 |        0.593 |      -0.027 |
|   134 | BHIWANDI RURAL             |          0.698 |        0.725 |      -0.028 |
|    58 | KAMTHI                     |          0.627 |        0.654 |      -0.028 |
|    67 | ARMORI                     |          0.756 |        0.784 |      -0.028 |
|   198 | SHIRUR                     |          0.675 |        0.703 |      -0.028 |
|   257 | KOREGAON                   |          0.762 |        0.791 |      -0.029 |
|    85 | BHOKAR                     |          0.749 |        0.778 |      -0.029 |
|   221 | NEVASA                     |          0.783 |        0.813 |      -0.029 |
|   102 | BADNAPUR                   |          0.732 |        0.761 |      -0.030 |
|   246 | BARSHI                     |          0.716 |        0.745 |      -0.030 |
|    96 | PARBHANI                   |          0.642 |        0.672 |      -0.030 |
|   259 | KARAD NORTH                |          0.732 |        0.762 |      -0.031 |
|    98 | PATHRI                     |          0.694 |        0.725 |      -0.031 |
|   100 | GHANSAWANGI                |          0.755 |        0.787 |      -0.031 |
|   283 | ISLAMPUR                   |          0.731 |        0.763 |      -0.032 |
|   261 | PATAN                      |          0.724 |        0.756 |      -0.032 |
|   109 | AURANGABAD EAST            |          0.590 |        0.622 |      -0.032 |
|    37 | BADNERA                    |          0.561 |        0.593 |      -0.032 |
|    78 | YAVATMAL                   |          0.620 |        0.652 |      -0.032 |
|    35 | KARANJA                    |          0.638 |        0.670 |      -0.033 |
|   192 | ALIBAG                     |          0.755 |        0.788 |      -0.033 |
|    69 | AHERI                      |          0.722 |        0.755 |      -0.033 |
|    47 | WARDHA                     |          0.640 |        0.673 |      -0.033 |
|   248 | SOLAPUR CITY NORTH         |          0.566 |        0.599 |      -0.033 |
|   287 | TASGAON - KAVATHE MAHANKAL |          0.733 |        0.766 |      -0.033 |
|   250 | AKKALKOT                   |          0.648 |        0.681 |      -0.033 |
|   227 | KARJAT JAMKHED             |          0.732 |        0.766 |      -0.034 |
|   110 | PAITHAN                    |          0.758 |        0.792 |      -0.034 |
|   127 | IGATPURI                   |          0.746 |        0.780 |      -0.034 |
|   112 | VAIJAPUR                   |          0.741 |        0.776 |      -0.035 |
|   245 | MADHA                      |          0.741 |        0.776 |      -0.035 |
|   189 | KARJAT                     |          0.735 |        0.771 |      -0.035 |
|   107 | AURANGABAD CENTRAL         |          0.576 |        0.611 |      -0.035 |
|    87 | NANDED SOUTH               |          0.622 |        0.657 |      -0.035 |
|   220 | SHRIRAMPUR                 |          0.684 |        0.720 |      -0.036 |
|    48 | KATOL                      |          0.681 |        0.717 |      -0.036 |
|   225 | AHMEDNAGAR CITY            |          0.620 |        0.656 |      -0.036 |
|    95 | JINTUR                     |          0.735 |        0.771 |      -0.036 |
|    31 | AKOLA EAST                 |          0.598 |        0.634 |      -0.036 |
|   281 | MIRAJ                      |          0.643 |        0.679 |      -0.036 |
|   114 | MALEGAON CENTRAL           |          0.680 |        0.716 |      -0.036 |
|   216 | AKOLE                      |          0.701 |        0.737 |      -0.037 |
|   199 | DAUND                      |          0.718 |        0.755 |      -0.037 |
|   280 | SHIROL                     |          0.763 |        0.799 |      -0.037 |
|   217 | SANGAMNER                  |          0.733 |        0.770 |      -0.037 |
|   285 | PALUS - KADEGAON           |          0.772 |        0.809 |      -0.037 |
|    80 | ARNI                       |          0.708 |        0.745 |      -0.038 |
|    79 | DIGRAS                     |          0.738 |        0.775 |      -0.038 |
|    92 | BASMATH                    |          0.731 |        0.769 |      -0.038 |
|   247 | MOHOL                      |          0.677 |        0.715 |      -0.038 |
|   120 | SINNAR                     |          0.729 |        0.767 |      -0.038 |
|   267 | RAJAPUR                    |          0.623 |        0.662 |      -0.038 |
|    61 | BHANDARA                   |          0.663 |        0.702 |      -0.039 |
|   121 | NIPHAD                     |          0.721 |        0.760 |      -0.039 |
|    43 | MORSHI                     |          0.697 |        0.736 |      -0.039 |
|   265 | CHIPLUN                    |          0.671 |        0.710 |      -0.039 |
|   219 | KOPARGAON                  |          0.693 |        0.733 |      -0.039 |
|   118 | CHANDVAD                   |          0.749 |        0.788 |      -0.040 |
|    59 | RAMTEK                     |          0.698 |        0.738 |      -0.040 |
|   226 | SHRIGONDA                  |          0.718 |        0.758 |      -0.040 |
|   119 | YEVLA                      |          0.742 |        0.782 |      -0.040 |
|   278 | HATKANANGLE                |          0.744 |        0.784 |      -0.040 |
|    49 | SAVNER                     |          0.668 |        0.708 |      -0.041 |
|   255 | PHALTAN                    |          0.690 |        0.731 |      -0.041 |
|    30 | AKOLA WEST                 |          0.559 |        0.600 |      -0.041 |
|   191 | PEN                        |          0.710 |        0.751 |      -0.041 |
|   276 | KOLHAPUR NORTH             |          0.635 |        0.676 |      -0.041 |
|   254 | MALSHIRAS                  |          0.667 |        0.710 |      -0.042 |
|   215 | KASBA PETH                 |          0.572 |        0.614 |      -0.043 |
|   233 | PARLI                      |          0.730 |        0.773 |      -0.043 |
|    51 | UMRED                      |          0.688 |        0.733 |      -0.045 |
|     4 | NAWAPUR                    |          0.790 |        0.835 |      -0.045 |
|   256 | WAI                        |          0.653 |        0.698 |      -0.045 |
|   117 | KALWAN                     |          0.761 |        0.807 |      -0.045 |
|   224 | PARNER                     |          0.678 |        0.724 |      -0.046 |
|   122 | DINDORI                    |          0.757 |        0.803 |      -0.047 |
|    77 | RALEGAON                   |          0.717 |        0.764 |      -0.047 |
|    55 | NAGPUR CENTRAL             |          0.548 |        0.596 |      -0.047 |
|    29 | BALAPUR                    |          0.682 |        0.729 |      -0.048 |
|   244 | KARMALA                    |          0.672 |        0.720 |      -0.048 |
|    38 | AMRAVATI                   |          0.541 |        0.589 |      -0.048 |
|    45 | DEOLI                      |          0.665 |        0.714 |      -0.048 |
|   135 | SHAHAPUR                   |          0.680 |        0.730 |      -0.050 |
|   195 | JUNNAR                     |          0.664 |        0.714 |      -0.050 |
|   194 | MAHAD                      |          0.690 |        0.741 |      -0.051 |
|   270 | SAWANTWADI                 |          0.690 |        0.741 |      -0.051 |
|    28 | AKOT                       |          0.657 |        0.708 |      -0.051 |
|    76 | WANI                       |          0.742 |        0.794 |      -0.052 |
|   201 | BARAMATI                   |          0.689 |        0.741 |      -0.052 |
|    32 | MURTIZAPUR                 |          0.639 |        0.692 |      -0.053 |
|    46 | HINGANGHAT                 |          0.681 |        0.735 |      -0.054 |
|   197 | KHED ALANDI                |          0.656 |        0.713 |      -0.057 |
|    44 | ARVI                       |          0.690 |        0.747 |      -0.058 |
|   268 | KANKAVLI                   |          0.665 |        0.726 |      -0.060 |
|   269 | KUDAL                      |          0.693 |        0.756 |      -0.062 |
|   196 | AMBEGAON                   |          0.673 |        0.736 |      -0.063 |
|    39 | TEOSA                      |          0.647 |        0.710 |      -0.063 |
|    40 | DARYAPUR                   |          0.635 |        0.700 |      -0.064 |
|    42 | ACHALPUR                   |          0.687 |        0.753 |      -0.066 |
|    36 | DHAMANGAON RAILWAY         |          0.664 |        0.731 |      -0.067 |

Constituency-wise Female vs. Male Turnout Gap

An examination of constituency-level voter turnout reveals that while
female participation has increased across Maharashtra, male turnout
still exceeds female turnout in a majority of constituencies. Of the 288
constituencies analyzed, only a small fraction (approximately 40)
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
the equitable reach and impact of mobilization schemes like Laadki Bahin
Yojana.

## Constituencies where Female turnout exceeded male turnout

``` r
positive_gap_constituencies <- turnout_gender_comparison %>%
  filter(Turnout_Gap > 0) %>%
  arrange(desc(Turnout_Gap))                              #constituencies with more female turnout that males only considered in this 

# Display the table
knitr::kable(positive_gap_constituencies, digits = 3,
             caption = "Constituencies Where Female Turnout Exceeded Male Turnout")
```

| AC No | AC Name                | Female_Turnout | Male_Turnout | Turnout_Gap |
|------:|:-----------------------|---------------:|-------------:|------------:|
|   187 | COLABA                 |          0.474 |        0.422 |       0.052 |
|   137 | BHIWANDI EAST          |          0.540 |        0.491 |       0.050 |
|   150 | AIROLI                 |          0.562 |        0.523 |       0.039 |
|   128 | DAHANU                 |          0.751 |        0.716 |       0.035 |
|   136 | BHIWANDI WEST          |          0.563 |        0.530 |       0.034 |
|   172 | ANUSHAKTI NAGAR        |          0.557 |        0.526 |       0.031 |
|   178 | DHARAVI                |          0.516 |        0.488 |       0.028 |
|   168 | CHANDIVALI             |          0.544 |        0.518 |       0.027 |
|   171 | MANKHURD SHIVAJI NAGAR |          0.536 |        0.510 |       0.026 |
|   210 | KOTHRUD                |          0.540 |        0.514 |       0.026 |
|   182 | WORLI                  |          0.549 |        0.524 |       0.025 |
|   207 | BHOSARI                |          0.626 |        0.606 |       0.020 |
|   159 | DINDOSHI               |          0.588 |        0.569 |       0.019 |
|   179 | SION KOLIWADA          |          0.546 |        0.527 |       0.019 |
|   177 | VANDRE WEST            |          0.522 |        0.505 |       0.017 |
|   183 | SHIVADI                |          0.562 |        0.549 |       0.013 |
|   264 | GUHAGAR                |          0.624 |        0.611 |       0.013 |
|   211 | KHADAKWASALA           |          0.572 |        0.559 |       0.013 |
|   154 | MAGATHANE              |          0.600 |        0.588 |       0.013 |
|   147 | KOPRI - PACHPAKHADI    |          0.605 |        0.593 |       0.012 |
|   131 | BOISAR                 |          0.682 |        0.669 |       0.012 |
|   174 | KURLA                  |          0.537 |        0.527 |       0.010 |
|   240 | UMARGA                 |          0.623 |        0.613 |       0.010 |
|   271 | CHANDGAD               |          0.755 |        0.745 |       0.010 |
|   151 | BELAPUR                |          0.558 |        0.548 |       0.010 |
|   188 | PANVEL                 |          0.591 |        0.582 |       0.009 |
|   162 | MALAD WEST             |          0.554 |        0.545 |       0.009 |
|   163 | GOREGAON               |          0.560 |        0.553 |       0.007 |
|   145 | MIRA BHAYANDAR         |          0.521 |        0.514 |       0.006 |
|   153 | DAHISAR                |          0.587 |        0.581 |       0.006 |
|   164 | VERSOVA                |          0.517 |        0.512 |       0.006 |
|   175 | KALINA                 |          0.530 |        0.524 |       0.005 |
|   166 | ANDHERI EAST           |          0.585 |        0.580 |       0.005 |
|   173 | CHEMBUR                |          0.552 |        0.547 |       0.005 |
|    17 | CHALISGAON             |          0.619 |        0.614 |       0.005 |
|   184 | BYCULLA                |          0.533 |        0.528 |       0.005 |
|   144 | KALYAN RURAL           |          0.580 |        0.577 |       0.003 |
|   160 | KANDIVALI EAST         |          0.549 |        0.546 |       0.003 |
|   146 | OVALA - MAJIWADA       |          0.526 |        0.523 |       0.003 |
|   149 | MUMBRA - KALWA         |          0.523 |        0.520 |       0.003 |
|   165 | ANDHERI WEST           |          0.538 |        0.535 |       0.003 |
|   206 | PIMPRI                 |          0.519 |        0.517 |       0.002 |
|   132 | NALASOPARA             |          0.575 |        0.573 |       0.002 |
|   161 | CHARKOP                |          0.579 |        0.577 |       0.002 |
|   133 | VASAI                  |          0.616 |        0.614 |       0.002 |
|   237 | UDGIR                  |          0.672 |        0.670 |       0.002 |
|    91 | MUKHED                 |          0.702 |        0.701 |       0.002 |
|   167 | VILE PARLE             |          0.571 |        0.569 |       0.002 |
|   212 | PARVATI                |          0.562 |        0.561 |       0.001 |
|    66 | AMGAON                 |          0.725 |        0.724 |       0.001 |

Constituencies Where Female Turnout Exceeded Male Turnout

The largest turnout gaps favoring women were recorded in Colaba (+5.2%),
Bhiwandi East (+5.0%), and Airoli (+3.9%), suggesting that women’s
mobilization efforts especially in urban, semi-urban, and tribal regions
like Dahanu have seen localized success. Several of these constituencies
lie in Mumbai Metropolitan Region (e.g., Worli, Dharavi, Mankhurd
Shivaji Nagar, Andheri, Versova) and Pune district (Kothrud, Bhosari,
Khadakwasala), indicating stronger institutional presence,
accessibility, and perhaps targeted engagement programs. Even rural or
tribal belts like Chalisgaon, Amgaon, and Boisar report marginally
higher female turnout, highlighting pockets of gender empowerment.
However, while the gap is positive, it is modest most margins are within
1–2 percentage points, suggesting that while progress is evident, the
transformation is still in its early stages and not yet widespread.

## Party wise wins in constituencies where Female turnout was more than male turnout

``` r
positive_gap <- turnout_gender_comparison %>%
  filter(Female_Turnout > Male_Turnout)

positive_gap_with_party <- positive_gap %>%
  left_join(top_party, by = "AC No")
party_wins_positive_gap <- positive_gap_with_party %>% group_by(Party) %>% summarise(Seats_Won = n()) %>%arrange(desc(Seats_Won))
                                      #party wise wins in constituencies with more female voter turnout rate than males
knitr::kable(
  party_wins_positive_gap,
  caption = "Party-wise Wins in Constituencies Where Female Turnout Exceeded Male Turnout"
)
```

| Party                                           | Seats_Won |
|:------------------------------------------------|----------:|
| Bharatiya Janata Party                          |        23 |
| Shiv Sena                                       |         9 |
| Shiv Sena (Uddhav Balasaheb Thackeray)          |         8 |
| Nationalist Congress Party                      |         3 |
| Indian National Congress                        |         2 |
| Samajwadi Party                                 |         2 |
| Communist Party of India (Marxist)              |         1 |
| Independent                                     |         1 |
| Nationalist Congress Party- Sharadchandra Pawar |         1 |

Party-wise Wins in Constituencies Where Female Turnout Exceeded Male
Turnout

In the 50 constituencies where female voter turnout exceeded male
turnout, the Bharatiya Janata Party (BJP) emerged as the dominant
political force, securing 23 seats, or half of the total. This suggests
that higher female participation did not necessarily translate into
gains for traditionally women-focused parties or alliances. Instead,
BJP’s organizational strength, welfare outreach (such as Ujjwala and
housing schemes), and strong local cadres may have resonated with women
voters. The Shiv Sena factions both the Eknath Shinde-led and Uddhav
Thackeray-led groups combined for 17 seats, indicating continued support
for the Sena brand across women-leaning constituencies. Interestingly,
the Congress (2) and NCP (combined 4) parties that often campaign on
social welfare platforms performed modestly. The presence of smaller
parties like the Samajwadi Party, CPI(M), and Independents also shows
that localized factors played a role.

## Conclusion

Among the 50 constituencies where female turnout exceeded male turnout,
the Bharatiya Janata Party (BJP) secured the highest number of wins (23
seats), followed by Shiv Sena (9) and Shiv Sena (UBT) (8).  
➤ This indicates that the BJP and its alliance partners (including
Eknath Shinde’s Shiv Sena faction and Nationalist Congress Party led by
Ajit Pawar) benefited the most electorally in areas where women were
more politically active than men. Was the women empowerment scheme in
favour of the ruling alliance? The data suggests yes constituencies with
higher female turnout did not disproportionately favor opposition
parties; instead, they largely aligned with the ruling Mahayuti alliance
(BJP + Shinde Sena + NCP-Ajit Pawar).  
➤ This supports the hypothesis that government schemes aimed at women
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

## Refernces

<https://www.kaggle.com/datasets/vishwajeetmjadhav/maharashtra-assembly-election-2024-result-dataset?select=male_female_voter_election_result.csv>
<br> <https://chatgpt.com/share/6878857c-e7d4-8009-8cf0-51eac3fd85d9>
<br>
<https://www.nceas.ucsb.edu/sites/default/files/2020-04/colorPaletteCheatsheet.pdf>
<br>
<https://stackoverflow.com/questions/10664662/how-to-test-when-condition-returns-numeric0-in-r/10665418>
<br>
<https://stackoverflow.com/questions/79630840/how-do-i-label-averages-row-without-wrecking-my-kable>
<br>
<https://www.thehindu.com/opinion/op-ed/maharashtras-populist-gamble-with-the-ladki-bahin-scheme/article68724617.ece>
<br>
<https://timesofindia.indiatimes.com/city/nagpur/ladki-bahin-yojana-key-to-mahayutis-electoral-victory-in-maharashtra/articleshow/115501083.cms>
<br>
<https://www.thehindu.com/opinion/op-ed/do-new-schemes-ahead-of-elections-amount-to-voter-bribes/article68923674.ece>
<br>
<https://www.hindustantimes.com/india-news/welfare-plan-led-by-ladki-bahin-affected-poll-results-101732388299673.html>
<br> <https://ggplot2.tidyverse.org/reference/ggtheme.html> <br>
<https://cran.r-project.org/web/packages/kableExtra/vignettes/awesome_table_in_html.html>
<br> <https://chatgpt.com/share/6878956d-c9f4-8009-8bca-55df23b32b8a>
<br>
<https://stackoverflow.com/questions/2100907/how-can-i-remove-delete-a-large-file-from-the-commit-history-in-the-git-reposito>
