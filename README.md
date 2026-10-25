# r/antiwork: What Drives Online Work Critique?

Which topics shape the discussion in [r/antiwork](https://www.reddit.com/r/antiwork/), and how do
users talk about them? A mixed-methods text analysis of 720,000 comments from January 2019 to
June 2021, the period in which the community grew twentyfold.

![R](https://img.shields.io/badge/R-quanteda%20%7C%20tidytext-276DC3?logo=r&logoColor=white)
![Python](https://img.shields.io/badge/Python-Pushshift%20API-3776AB?logo=python&logoColor=white)
![License: MIT](https://img.shields.io/badge/license-MIT-green)

## Findings

| | Posts | Comments |
|---|---:|---:|
| Collected | 41,522 | 873,205 |
| After cleaning | 34,461 | 721,741 |
| Users | 16,733 | 117,910 |

- **Growth.** Active users per month rose from about 1,300 to 25,700. With 346,000 subscribers,
  most members only read and vote.
- **A few voices dominate.** 0.1 % of commenters wrote 10 % of all comments, and half of all
  interactions happened in 5.6 % of the posts.
- **Power users bring a pessimistic frame.** Outside r/antiwork, the most active users meet in
  *LateStageCapitalism*, *lostgeneration*, *ABoringDystopia* and *collapse*. 14 of the 17
  political subreddits they visit lean left.
- **The vocabulary is its own.** Against a reference corpus of 1.5 million r/AskReddit comments,
  slang such as *hustle*, *grind*, *wfh* and *ubi* stands out. The most frequent word pair is
  *minimum wage* (11,007 times).
- **Topics follow the news.** 2019 is about Andrew Yang's basic income and Bernie Sanders' job
  guarantee, 2020 about the pandemic and evictions, early 2021 about working from home, restaurant
  jobs, tips and the wave of resignations.

Underneath the anger, the shared theme is a positive one: the wish for more autonomy over one's
own life, from shorter hours to time for "the important things".

<p align="center">
  <img src="figures/keywords_vs_askreddit.png" width="49%" alt="Word cloud of r/antiwork keywords against r/AskReddit, scaled by log-likelihood">
  <img src="figures/power_user_subreddits.png" width="49%" alt="Word cloud of the subreddits most active r/antiwork users also post in">
</p>
<p align="center"><sub><b>Left:</b> keywords against r/AskReddit (without <i>work</i>, <i>job</i>, <i>people</i>).
<b>Right:</b> where the most active users post besides r/antiwork, scaled by number of users.</sub></p>

## How it works

The data were collected with the [Pushshift](https://arxiv.org/abs/2001.08435) API in Python
([PMAW](https://github.com/mattpodolak/pmaw), script not included) and analysed in R. Quantitative steps structure the
corpus, then a sample of 1,552 high-engagement threads is read closely ("blended reading").

| Script | Step |
|---|---|
| `1_`, `2_` | clean posts, comments and the r/AskReddit reference |
| `3_`, `3.5_` | user activity, concentration, subreddits of power users |
| `4_`, `5_` | word frequencies, keyness (log-likelihood) overall and per year |
| `6_` | sentiment with the Bing and AFINN lexicons |
| `7_` | keywords in context, n-grams, co-occurrence network |
| `8_`, `9_` | pseudonymise users, export the close-reading sample |

## Run it

Put the Pushshift CSVs in `Data/` and run the scripts in order. `8_Anonymize.R` needs a secret salt:
set `ANON_SALT` in `~/.Renviron`.

```r
install.packages(c("tidyverse", "quanteda", "quanteda.textstats", "quanteda.textplots",
                   "tidytext", "textdata", "lubridate", "reshape2", "wordcloud", "RColorBrewer",
                   "igraph", "ggraph", "patchwork", "digest"))
```

The data are not included. Usernames are never reported, and the export for close reading is
pseudonymised.

## Known issues

- The code was corrected in October 2026: percentages in the descriptive analysis, URL cleaning
  and the thresholds for "most active users" are now computed instead of hard-coded. Numbers can
  differ slightly from the original write-up.
- Pushshift stores posts right after creation, so vote scores and full user histories are missing.
- General sentiment lexicons misread the community's language (*work* is not positive here) and
  treat swearing as plain negativity.

## License

Code under [MIT](LICENSE). Reddit content is not part of this repository.
