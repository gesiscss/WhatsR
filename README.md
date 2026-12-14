# WhatsR
[![DOI](https://zenodo.org/badge/DOI/10.5281/zenodo.7875621.svg)](https://doi.org/10.5281/zenodo.7875621)
[![R-CMD-check](https://github.com/gesiscss/WhatsR/actions/workflows/r-cmd-check.yml/badge.svg)](https://github.com/gesiscss/WhatsR/actions/workflows/r-cmd-check.yml)
[![CRAN status](https://www.r-pkg.org/badges/version/WhatsR)](https://www.r-pkg.org/badges/version/WhatsR)
[![Downloads](https://cranlogs.r-pkg.org/badges/WhatsR)](https://cran.r-project.org/package=WhatsR)
[![TotalDownloads](https://cranlogs.r-pkg.org/badges/grand-total/WhatsR?color=orange)](https://CRAN.R-project.org/package=WhatsR)

<img src="docs/reference/figures/WhatsR_sticker.png" align="right" alt="WhatsR Sticker" width="120">

This is an R-package to import exported WhatsApp chatlogs, parse them into a usable dataframe format and thereby enable further analysis. This parser was built with the goal to work with chat logs extracted on Android as well as iOS devices, run on Linux, Mac and Windows, and to be able to handle multiple languages. WhatsR includes language profiles from real exports for 82 Android and 60 iPhone system language settings. The repo also contains a function to scrape and update the emoji_dictionary, should new emoji be added to WhatsApp in the meantime.

## How to set it up?
 
### 1) Requirements
 
 - On Windows, install Rtools if you need to build packages from source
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
locales <- read.csv(
  system.file("extdata", "parser", "Locales.csv", package = "WhatsR"),
  fileEncoding = "UTF-8"
)
subset(locales, OS == "ios", select = c(Language, LanguageName))
```

The parser and generator share three CSV tables in `inst/extdata/parser/`.

- `Languages.csv` contains one export rule per row. `Pattern` contains ICU
  regular expressions, including the rules for older English and German
  exports. `Value` stores message templates for generation and literal markers
  for features such as attachments. A notice's key identifies the event, and
  its qualifier identifies the text to match. Notice patterns match varying
  names, titles, durations and participant counts within the surrounding wording.
- `Locales.csv` contains the locale tag, display name, default date order and
  digit set for each platform.
- `TimestampFormats.csv` contains the 24-hour and AM/PM templates and the
  observed timestamp signatures for each platform and locale. The iPhone's
  default date format has its own column. Signatures can be specific to group
  or one-to-one exports.

The files are sorted by `Language` and `OS`. The timestamp table is also
sorted by `TimestampFormat`.

Automatic language detection uses known wording throughout the export. Android
also uses timestamp layouts and digit settings. A cropped transcript can be
parsed without its encryption or group-creation notice. When the evidence does
not identify a single locale, WhatsR can apply rules from multiple candidates.

With automatic date detection, ambiguous day/month dates produce a warning and use day first. Set the order from the written export when you know it. WhatsApp sometimes ignores a phone setting. In particular, both Bengali and Urdu exports used 12-hour timestamps even with the phone set to 24 hours. The generator accepts the observed clock layouts for each language. Some Android day-period spellings are tied to particular hours. When a group fixture has only those spellings available, the generator uses the hours supported by the recorded layout.

Android exports use the same newline inside messages and between records. The parser uses surrounding timestamps and sender information to keep recognizable quoted headers in their original message. A typed line indistinguishable from a genuine record can still start a new row.

The regular tests include real Android timer and multiline excerpts for all 82 captured system locales, historical English and German iPhone missed calls, and short records from each of the 155 current iPhone exports. To run the full-archive comparisons, set `WHATSR_ANDROID_CORPUS` and `WHATSR_IOS_CORPUS` to the respective December 2026 `1on1` directories and run the test suite. The Android comparison checks message boundaries and timer attribution in all 328 ZIPs. The iPhone comparison checks each ZIP against the reference conversation, attachment list, and observed clock output. Set `WHATSR_GROUP_CORPUS` to the directory containing `group-language-exports.tsv` to check the group ZIPs against independently annotated system notices and reference timestamps. This also checks attachment and location coverage.


## Explore a chat interactively

```r
install.packages("shiny") # Once
chat <- parse_chat("WhatsApp Chat.zip", anonymize = "add")
explore_chat(chat)
```

The Explore tab shows message or token activity across the chat history. Its chart link opens the cumulative Messages or Tokens over time plot. The date range, sender, and WhatsApp System Messages filters apply across Explore, Visualizations, and Data. In Visualizations, use **Categories** to choose individual message features and **Display options** to adjust the automatic limits. The **Network** chart offers Replies, Mentions, and Activity over time.

Combined chats open in Anonymized view. Switch to Raw to read message text or use word clouds, keyword dispersion, and maps. The Data tab supports search, sorting, and pagination in either view.

## Searchable HTML transcripts

Use `export_chat_html()` to turn a parsed chat into a [scrollable, searchable transcript](docs/reference/figures/chat-transcript.html). Open the generated file in any browser. It works offline and shows the transcript’s UTC time range below the title by default.

```r
library(WhatsR)
example_path <- system.file("extdata", "examples", "englishandroid24h.txt", package = "WhatsR")
chat <- parse_chat(example_path, anonymize = "add")

file <- export_chat_html(chat, tempfile(fileext = ".html"), title = "Example chat")
browseURL(file)

anonymous_file <- export_chat_html(
  chat, tempfile(fileext = ".html"), title = "Anonymized example chat", anonymize = TRUE
)
```

Search by text or sender and move through results with the arrows or Enter. In an anonymized transcript, messages show retained details such as emoji, link domains, file types and location markers, or `[X Tokens]` when only the token count is available. You can also pass a chat already parsed with `anonymize = TRUE`. Set `outgoing` to choose which sender appears on the right, or use `background` to embed a PNG wallpaper.

## Examples

The figures below use a simulated chat and public landmarks. The [figure gallery](docs/reference/figures/) shows additional plot variants. Load the bundled example to try the code, or substitute your own export.

```r
library(WhatsR)
example_path <- system.file("extdata", "examples", "ParsedWhatsAppChat.rds", package = "WhatsR")
data <- readRDS(example_path)
```

### Token Summary per Person

```
summarize_tokens_per_person(data)
```

The console summary shows each sender’s message counts, token statistics, and time span.


### Message Distribution
Distribution of sent Messages.

```
plot_messages(data, plot = "cumsum", exclude_sm = TRUE)
```

![Cumulative messages by sender](docs/reference/figures/plot_messages()_cumsum.png)

### Token Distribution
Distribution of sent Tokens (words).

```
plot_tokens(data, plot = "violin", exclude_sm = TRUE)
```

![Message length distribution by sender](docs/reference/figures/plot_tokens()_violin.png)


### Tokens over Time
Distribution of sent Tokens per Person over time

```
plot_tokens_over_time(data, plot = "hour", exclude_sm = TRUE)
```

![Tokens by hour of day UTC](docs/reference/figures/plot_tokens_over_time()_hours.png)

### Wordcloud
Wordcloud of sent tokens, seperately for each participant.

```
plot_wordcloud(data, comparison = TRUE, exclude_sm = TRUE, remove_stops = FALSE, min_occur = 5)
```
![Three word clouds, one per sender](docs/reference/figures/plot_wordcloud()_comparison.png)

### Lexical Dispersion Plot
Occurrences of the example words “dolor” and “vitae” in the simulated chat.
```
plot_lexical_dispersion(data, keywords = c("dolor", "vitae"), x_axis = "time", exclude_sm = TRUE)
```
![Occurrences of dolor and vitae by sender and time](docs/reference/figures/plot_lexical_dispersion().png)

### Sent Links
Amount of sent Links per person and over time

```
plot_links(data, plot = "heatmap", exclude_sm = TRUE)
```
![Links by weekday and hour](docs/reference/figures/plot_links()_heatmap.png)


### Sent Smilies
Amount of sent Smilies over time
```
plot_smilies(data, plot = "cumsum", exclude_sm = TRUE)
```

![Cumulative smiley counts by sender](docs/reference/figures/plot_smilies()_cumsum.png)


### Sent Emoji
Amount of sent emoji per person

```
plot_emoji(data, plot = "splitbar", top = 10, exclude_sm = TRUE)
```
![Emoji frequencies compared across senders](docs/reference/figures/plot_emoji()_splitbar.png)

### Location Visualization
Plotting mentioned locations by persons

```
plot_locations(data)
```
![Six public landmarks on a Berlin map](docs/reference/figures/plot_location().png)

### Replytimes
Plotting time it takes to respond
```
plot_replytimes(data, type = "replytime", exclude_sm = TRUE)
```
![Reply time boxplots by sender](docs/reference/figures/plot_replytimes().png)

### Sent Media
Amount of sent Media files per person and over time

```
plot_media(data, plot = "bar", exclude_sm = TRUE)
```
![Media counts by file extension](docs/reference/figures/plot_media()_bar.png)


### Interactive reply and mention networks

The default `plot_network()` view connects each sender to the author of the preceding message. Set `collapse_sessions = TRUE` to treat consecutive messages from one sender as replies to the preceding sender. Set `network_type = "mention"` to show WhatsApp tags. Reparse with the current package to populate the `Mentions` column. A chat parsed with `anonymize = TRUE` uses `Person_X` labels.

```r
plot_network(data, exclude_sm = TRUE)
group <- parse_chat("group-export.zip", anonymize = TRUE)
plot_network(group, network_type = "mention", exclude_sm = TRUE)
```

![Directed reply network for three participants](docs/reference/figures/plot_network()_image.png)

#### Replay the conversation

Set `mode = "timeline"` to replay the reply network one message at a time or one UTC day at a time. Select the counts you want with `edgetype`. Nodes appear as participants join the conversation, edge widths and labels show running totals, and increases flash briefly at each step. Play, pause, step forward or backward, or jump to the end. Click a participant or an edge to focus on its connections.

```r
plot_network(
  data,
  mode = "timeline",
  step = "day",
  edgetype = c("TokCount", "EmojiCount"),
  exclude_sm = TRUE
)
```

[Try the interactive timeline](docs/reference/figures/plot_network.html#timeline).

![Reply activity timeline near the end of playback](docs/reference/figures/plot_network()_timeline.png)
