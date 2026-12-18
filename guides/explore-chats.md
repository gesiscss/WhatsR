[Overview](../README.md) | [Setup](setup.md) | [Languages & Timestamps](languages-and-timestamps.md) | **Explore chats** | [Visualization](visualization.md) | [Data Donations](data-donations.md)

# Explore chats

## Chat Explorer

```r
library(WhatsR)

# Install Shiny only if needed
if (!requireNamespace("shiny", quietly = TRUE)) {
  install.packages("shiny")
}

# Open a bundled example with both raw and anonymized columns
path <- system.file(
  "extdata", "examples", "englishandroid24h.txt",
  package = "WhatsR"
)
chat <- parse_chat(path, anonymize = "add")
explore_chat(chat)
```

The explorer opens in **Anonymized** view. Switch to **Raw** to read the messages or use word clouds, keyword dispersion and maps. The date range, sender and system message filters apply across all three tabs.

Plots and statistics treat excluded senders as if they had never participated. This can change [reply times and who appears to have replied to whom](visualization.md#filtering-by-sender).

- **Explore** shows how message and token counts change over time. Select the chart link to see cumulative counts.
- **Visualizations** lets you choose message features under **Categories** and adjust chart limits under **Display options**. The **Network** chart shows replies, mentions or activity over time.
- **Data** lets you search, sort and page through individual messages.

![Chat Explorer showing daily message counts and activity by participant](../docs/reference/figures/chat-explorer.png)

## Searchable HTML transcripts

Use `export_chat_html()` to save a searchable transcript. Open the file in any browser, even offline. The time range below the title shows the chat’s time zone. Message times and day headings use that same zone.

```r
# Use the chat from the example above after stopping the Shiny app in R
file <- export_chat_html(
  chat,
  tempfile(fileext = ".html"),
  title = "Example chat"
)
browseURL(file)

# Save a second transcript with anonymized content
anonymous_file <- export_chat_html(
  chat,
  tempfile(fileext = ".html"),
  title = "Anonymized example chat",
  anonymize = TRUE
)
```

Search by text or sender and move through results with the arrows or Enter. In an anonymized transcript, messages show retained details such as emoji, link domains, file types and location markers, or `[X Tokens]` when only the token count is available. You can also pass a chat already parsed with `anonymize = TRUE`. Set `outgoing` to choose which sender appears on the right, or use `background` to embed a PNG wallpaper.

![Searchable HTML transcript of a weekend book swap](../docs/reference/figures/chat-transcript.png)

---

[← Languages & Timestamps](languages-and-timestamps.md) | [Visualization →](visualization.md)
