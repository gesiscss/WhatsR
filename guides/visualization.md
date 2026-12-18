[Overview](../README.md) | [Setup](setup.md) | [Languages & Timestamps](languages-and-timestamps.md) | [Explore chats](explore-chats.md) | **Visualization** | [Data Donations](data-donations.md)

# Visualization

The figures below use a simulated chat and public landmarks. The [figure gallery](../docs/reference/figures/) shows additional plot variants. Load the bundled example to try the code, or substitute your own export.

```r
library(WhatsR)
example_path <- system.file(
  "extdata", "examples", "ParsedWhatsAppChat.rds",
  package = "WhatsR"
)
data <- readRDS(example_path)
```

## Filtering by sender

When you select senders with `names` in `tailor_chat()`, a plot or a summary, WhatsR calculates the results as if the excluded senders had never participated.

For example, Alice writes at 10:00, Bob at 10:03 and Carla at 10:05. With all three senders, WhatsR counts Carla’s message as a reply to Bob after two minutes. If you exclude Bob, it counts as a reply to Alice after five minutes. Removing a sender can also combine separate messages from the same person into one streak.

## Token summary by sender

```r
summarize_tokens_per_person(data)
```

The console summary shows each sender’s message counts, token statistics, and time span.

## Messages over time

Compare the cumulative number of messages sent by each person.

```r
plot_messages(data, plot = "cumsum", exclude_sm = TRUE)
```

![Cumulative messages by sender](../docs/reference/figures/plot_messages()_cumsum.png)

## Message length

Compare the distribution of message lengths in tokens for each sender.

```r
plot_tokens(data, plot = "violin", exclude_sm = TRUE)
```

![Message length distribution by sender](../docs/reference/figures/plot_tokens()_violin.png)

## Tokens by hour

See when each person writes the most over the course of a day.

```r
plot_tokens_over_time(data, plot = "hour", exclude_sm = TRUE)
```

![Tokens by hour of day](../docs/reference/figures/plot_tokens_over_time()_hours.png)

## Word clouds

Compare the most frequent words used by each person.

```r
plot_wordcloud(
  data,
  comparison = TRUE,
  exclude_sm = TRUE,
  remove_stops = FALSE,
  min_occur = 5
)
```

![Three word clouds, one per sender](../docs/reference/figures/plot_wordcloud()_comparison.png)

## Lexical dispersion

See when each sender used the words “dolor” and “vitae”.

```r
plot_lexical_dispersion(
  data,
  keywords = c("dolor", "vitae"),
  x_axis = "time",
  exclude_sm = TRUE
)
```

![Occurrences of dolor and vitae by sender and time](../docs/reference/figures/plot_lexical_dispersion().png)

## Shared links

See which days and hours account for the most shared links.

```r
plot_links(data, plot = "heatmap", exclude_sm = TRUE)
```

![Links by weekday and hour](../docs/reference/figures/plot_links()_heatmap.png)

## Smilies

Compare cumulative counts of text emoticons by sender.

```r
plot_smilies(data, plot = "cumsum", exclude_sm = TRUE)
```

![Cumulative smiley counts by sender](../docs/reference/figures/plot_smilies()_cumsum.png)

## Emoji

Compare the ten most frequent emoji by sender. Use the AGG graphics device described in [Setup](setup.md). The package includes an emoji dictionary. Use `download_emoji()` to retrieve an updated one.

```r
plot_emoji(data, plot = "splitbar", top = 10, exclude_sm = TRUE)
```

![Emoji frequencies compared across senders](../docs/reference/figures/plot_emoji()_splitbar.png)

## Shared locations

Each dot marks a location shared in the chat. Its color identifies the sender. Click a dot in the interactive map to see when the location was shared. This example requires the optional `leaflet` package.

```r
plot_locations(data)
```

![Four locations shared by two senders in Berlin](../docs/reference/figures/plot_location().png)

## Reply times

Compare how long each person takes to reply.

```r
plot_replytimes(data, type = "replytime", exclude_sm = TRUE)
```

![Reply time boxplots by sender](../docs/reference/figures/plot_replytimes().png)

## Shared media

Compare the file types shared by each sender.

```r
plot_media(data, plot = "bar", exclude_sm = TRUE)
```

![Media counts by file extension](../docs/reference/figures/plot_media()_bar.png)

## Interactive reply and mention networks

The default `plot_network()` view connects each sender to the author of the preceding message. Set `collapse_sessions = TRUE` to treat consecutive messages from one sender as replies to the preceding sender.

```r
plot_network(data, exclude_sm = TRUE, tz = "UTC")
```

![Directed reply network for three participants](../docs/reference/figures/plot_network()_image.png)

For a **mention network**, choose a group export where someone tagged another sender with @. WhatsR needs at least one tag it can match to a sender in the chat. The example uses pseudonyms such as `Person_1`.

```r
group <- parse_chat(file.choose(), anonymize = TRUE)
plot_network(group, network_type = "mention", exclude_sm = TRUE)
```

### Replay the conversation

Set `mode = "timeline"` to replay the reply network one message at a time. Use `step = "day"` to advance by calendar day in the selected time zone. Select the counts you want with `edgetype`. Nodes appear as participants join the conversation, edge widths and labels show running totals, and increases flash briefly at each step. Play, pause, step forward or backward, or jump to the end. Click a participant or an edge to focus on its connections.

```r
plot_network(
  data,
  mode = "timeline",
  step = "day",
  tz = "UTC",
  edgetype = c("TokCount", "EmojiCount"),
  exclude_sm = TRUE
)
```

Run the example above in R to play the timeline. The image below shows a single frame. Both network screenshots use UTC. Omit `tz = "UTC"` to use the chat’s own time zone.

![Reply activity timeline near the end of playback](../docs/reference/figures/plot_network()_timeline.png)

---

[← Explore chats](explore-chats.md) | [Data Donations →](data-donations.md)
