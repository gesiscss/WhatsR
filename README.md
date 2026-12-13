# WhatsR
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.7875621.svg)](https://doi.org/10.5281/zenodo.7875621)
[![R-CMD-check](https://github.com/gesiscss/WhatsR/actions/workflows/r-cmd-check.yml/badge.svg)](https://github.com/gesiscss/WhatsR/actions/workflows/r-cmd-check.yml)
[![CRAN status](https://www.r-pkg.org/badges/version/WhatsR)](https://www.r-pkg.org/badges/version/WhatsR)
[![Downloads](https://cranlogs.r-pkg.org/badges/WhatsR)](https://cran.r-project.org/package=WhatsR)
[![TotalDownloads](https://cranlogs.r-pkg.org/badges/grand-total/WhatsR?color=orange)](https://CRAN.R-project.org/package=WhatsR)

<img src="man/figures/WhatsR_sticker.png" align="right" alt="WhatsR Sticker" width="120">

This is an R-package to import exported WhatsApp chatlogs, parse them into a usable dataframe format and thereby enable further analysis. This parser was built with the goal to work with chat logs extracted on Android as well as iOS devices, run on Linux, Mac and Windows, and to be able to handle multiple languages. WhatsR includes language profiles from real exports for 82 Android and 60 iPhone system language settings. The repo also contains a function to scrape and update the emoji_dictionary, should new emoji be added to WhatsApp in the meantime.

## How to set it up?
 
### 1) Requirements
 
 - If on Windows, `RTools` needs to be installed and working
 - plotting emoji requires the `ragg` package and you need to set your graphics backend to `AGG` (In Rstudio: Tools > Global Options > Graphics > Backend)
 
### 2) Installing it

```R
 # for the most up-to-date GitHub version
 library(devtools)
 devtools::install_github("gesiscss/WhatsR")
 
 # from CRAN
 install.packages("WhatsR")
 
```
 
### 3) Testing it

```R
 # creating simulated chatlog (saved in working directory)
 simulated_raw_chat <- create_chatlog(language = "english")
 
 # parsing it
 simulated_parsed_chat <- parse_chat("Simulated_WhatsR_chatlog.txt")
 
 # plotting emojis contained in chat
 plot_emoji(simulated_parsed_chat, plot="bar")
 
```
 
### 4) Using it with your own data
 
#### Extract chat from your phone
 
  - For Android Phones: https://faq.whatsapp.com/en/android/23756533/?category=5245251
 
  - For Iphones: https://faq.whatsapp.com/en/iphone/20888066/?category=5245251#email
 
```R
 # parsing it
 simulated_parse_chat <- parse_chat("PATH/TO/YOUR/EXPORTED/FILE.txt")
 
  # plotting it
 plot_emoji(simulated_parse_chat, plot="bar")
```

## Scientific use
If you are using this package for your research, please cite the corresponding paper accordingly. You get the citation as a BibTex by running
```R
citation("WhatsR")
```
 
```
To cite package ‘WhatsR’ in publications use:

Kohne, J., Montag, C. ChatDashboard: A Framework to collect, link, and process donated WhatsApp Chat Log Data. Behav Res 56, 3658–3684 (2024). https://doi.org/10.3758/s13428-023-02276-1

A BibTeX entry for LaTeX users is

@article{kohne2024chatdashboard,
  title={Chat{D}ashboard: {A} {F}ramework to collect, link, and process donated {W}hats{A}pp {C}hat {L}og {D}ata},
  author={Kohne, Julian and Montag, Christian},
  journal={Behavior Research Methods},
  volume={56},
  number = {4},
  pages={3658--3684},
  year={2024},
  publisher={Springer},
  doi={10.3758/s13428-023-02276-1}
}

```

## Does this parser work with other languages too?

The current one-to-one reference corpus contains 328 Android exports and 155 iPhone exports. The iPhone corpus covers 60 system language settings, nine numeric date layouts, both clock modes, and exports with and without media. Some settings produce the same WhatsApp localization. The corpus samples combinations of these settings. The group reference corpus contains 328 Android and 154 iPhone exports across the same 82 Android and 60 iPhone system language settings. It covers both media modes and the clock and date layouts observed in the original ZIPs. The group exports came from one test group created on Android and exported from both phones.

```r
# Load the original ZIP. For a known month-first export, specify the date order.
chat <- parse_chat("chat.zip", date_order = "mdy")

# Write an iPhone transcript with French markers and year-month-day dates.
create_chatlog(os = "ios", language = "fr-FR", date_format = "DF09",
               time_format = "ampm", media_excluded = FALSE)

# Generate a French group fixture with native iPhone group notice templates.
create_chatlog(os = "ios", language = "fr-FR", chat_type = "group",
               n_chatters = 3, time_format = "ampm", path = NA)

# List the locale tags and language settings for the iPhone profiles.
rules <- read.csv(system.file("Languages.csv", package = "WhatsR"), fileEncoding = "UTF-8")
subset(rules, nzchar(Locale) & endsWith(Settings, "ios"), select = c(Locale, LanguageName))
```

With automatic date detection, ambiguous day/month dates produce a warning and use day first. Set the order from the written export when you know it. WhatsApp sometimes ignores a phone setting. In particular, both Bengali and Urdu exports used 12-hour timestamps even with the phone set to 24 hours. The generator accepts the observed clock layouts for each language. Some Android day-period spellings are tied to particular hours. When a group fixture has only those spellings available, the generator uses the hours supported by the recorded layout.

Android exports use the same newline inside messages and between records. The parser uses surrounding timestamps and sender information to keep recognizable quoted headers in their original message. A typed line indistinguishable from a genuine record can still start a new row.

The regular tests include real Android timer and multiline excerpts for all 82 captured system locales, historical English and German iPhone missed calls, and short records from each of the 155 current iPhone exports. To run the full-archive comparisons, set `WHATSR_ANDROID_CORPUS` and `WHATSR_IOS_CORPUS` to the respective December 2026 `1on1` directories and run the test suite. The Android comparison checks message boundaries and timer attribution in all 328 ZIPs. The iPhone comparison checks each ZIP against the reference conversation, attachment list, and observed clock output. Set `WHATSR_GROUP_CORPUS` to the directory containing `group-language-exports.tsv` to check the group ZIPs against independently annotated system notices and reference timestamps. This also checks attachment and location coverage.


## Explore a chat interactively

```r
install.packages("shiny") # Once
chat <- parse_chat("WhatsApp Chat.zip", anonymize = "add")
explore_chat(chat)
```

The hourly overview switches between record and token counts. Select a participant to filter the explorer, or select a feature count to open its plot. The dataset offers a compact reading view and a full-field table. Date and sender filters apply across tabs. Combined chats open with anonymized senders and metadata. Switch to the raw view to see messages, keyword plots, word clouds and maps. You can also use raw-only and anonymized-only chats directly.

## Searchable HTML transcripts

```r
chat <- parse_chat("chat-export.txt")
export_chat_html(chat, "chat.html", title = "Group chat", outgoing = "Alice")
```

Open the resulting file in a browser to scroll through the conversation or navigate search matches. The transcript is self-contained and works offline. Use `background = "wallpaper.png"` to embed a PNG. If you already have a parsed object in an `.rds` or `.RData` file, load it into R and pass that data frame directly.

For a transcript that omits message text and shows anonymized sender names and retained metadata, pass data parsed with `anonymize = TRUE`, or use `export_chat_html(chat, "anonymous.html", anonymize = TRUE)` with a combined parse.

## Examples

The package also includes some functions to compute additional metrics and visualize them. We will provide some basic examples for chats with two participants and for group chats with multiple participants here, for a complete overview, you can check the [documentation](man/) or the [figure section](man/figures/). The used chat is a chat that was parsed with the `anonimize = TRUE` parameter to exclude participant names. All plotting functions include multiple types of plots and additional parameters to restrict the range of the data.

### Token Summary per Person

```
summarize_tokens_per_person(data)
```

```
$`WhatsApp System Message`
$`WhatsApp System Message`$Timespan
$`WhatsApp System Message`$Timespan$Start
[1] "2020-10-27 18:51:00 UTC"

$`WhatsApp System Message`$Timespan$End
[1] "2022-10-06 19:57:00 UTC"


$`WhatsApp System Message`$TokenStats
   Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
      1       1       1       1       1       1 


$Person_1
$Person_1$Timespan
$Person_1$Timespan$Start
[1] "2020-10-27 18:51:00 UTC"

$Person_1$Timespan$End
[1] "2022-10-06 19:57:00 UTC"


$Person_1$TokenStats
   Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
  1.000   1.000   6.000   9.195  13.000 169.000 


$Person_2
$Person_2$Timespan
$Person_2$Timespan$Start
[1] "2020-10-27 18:51:00 UTC"

$Person_2$Timespan$End
[1] "2022-10-06 19:57:00 UTC"


$Person_2$TokenStats
   Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
   1.00    1.00    6.00   10.75   14.00  407.00 

```


### Message Distribution
Distribution of sent Messages.

```
plot_messages(data, plot = "cumsum", exclude_sm = TRUE)
```

![](man/figures/plot_messages()_cumsum.png)

### Token Distribution
Distribution of sent Tokens (words).

```
plot_tokens(data, plot = "violin", exclude_sm = TRUE)
```

![](man/figures/plot_tokens()_violin.png)


### Tokens over Time
Distribution of sent Tokens per Person over time

```
plot_tokens_over_time(data, plot = "hours", exclude_sm = TRUE)
```

![](man/figures/plot_tokens_over_time()_hours.png)

### Wordcloud
Wordcloud of sent tokens, seperately for each participant.

```
plot_wordcloud(data, comparison = TRUE, exclude_sm = TRUE, font_size=50, min_occur= 300)
```
![](man/figures/plot_wordcloud()_comparison.png)

### Lexical Dispersion Plot
Occurrences of keywords in the chat. Example keyword is "Weihnachten" (Christmas).
```
plot_lexical_dispersion(data,keywords = c("weihnachten"), exclude_sm = TRUE)
```
![](man/figures/plot_lexical_dispersion().png)

### Sent Links
Amount of sent Links per person and over time

```
plot_links(data, plot = "heatmap", exclude_sm = TRUE)
```
![](man/figures/plot_links()_heatmap.png)


### Sent Smilies
Amount of sent Smilies over time
```
plot_smilies(data, plot = "cumsum", exclude_sm = TRUE)
```

![](man/figures/plot_smilies()_cumsum.png)


### Sent Emoji
Amount of sent emoji per person

```
plot_emoji(data, plot = "splitbar", min_occur = 50, exclude_sm = TRUE)
```
![](man/figures/plot_emoji()_splitbar.png)

### Location Visualization
Plotting mentioned locations by persons

```
plot_locations(data)
```
![](man/figures/plot_locations().png)

### Replytimes
Plotting time it takes to respond
```
plot_replytimes(data, type = "replytime", exclude_sm = TRUE)
```
![](man/figures/plot_replytimes().png)

### Sent Media
Amount of sent Media files per person and over time

```
plot_media(data, plot = "bar", exclude_sm = TRUE)
```
![](man/figures/plot_media()_bar.png)


### Interactive Networks
The default network connects each message to the preceding author. Set
`collapse_sessions = TRUE` to group consecutive messages by the same sender.
Use `network_type = "mention"` to count WhatsApp member tags from the author to
the tagged sender. Reparse exports with the updated package to populate the
`Mentions` column. Parse with `anonymize = TRUE` to draw the network with
`Person_X` labels.

```r
plot_network(data)
group <- parse_chat("group-export.zip", anonymize = TRUE)
plot_network(group, network_type = "mention")
```

![](man/figures/plot_network()_image.png)

