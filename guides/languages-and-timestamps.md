[Overview](../README.md) | [Setup](setup.md) | **Languages & Timestamps** | [Explore chats](explore-chats.md) | [Visualization](visualization.md) | [Data Donations](data-donations.md)

# Languages & Timestamps

## Export languages

WhatsR recognizes exports from 82 Android and 60 iPhone language settings. It uses WhatsApp system notices and timestamp formats to identify the language of the export. The people in the chat can write in any language.

```r
library(WhatsR)

# Find the language code for your phone
path <- system.file(
  "extdata", "parser", "Locales.csv",
  package = "WhatsR"
)
locales <- read.csv(path, fileEncoding = "UTF-8")
locales[c("Language", "OS", "LanguageName")]
```

After parsing, check `attr(chat, "language")`. With the default `language = "auto"`, WhatsR reports the most specific match it can identify.

| Result | Meaning |
|---|---|
| `"de-DE"` | One export locale matches. |
| `"en"` | Several locales match, all English, such as `en-GB` and `en-US`. |
| `NA_character_` | The export could match more than one language. |

If you specify a language in `parse_chat()`, WhatsR records your choice. Older versions used `"auto"` whenever the locale was unclear.

## Time zones

> **Important**
>
> WhatsApp exports do not reliably include the time zone. `parse_chat()` assumes `Europe/Berlin`. Choose the time zone set on the phone when the chat was exported.

```r
library(WhatsR)

# Choose an export from a phone set to New York time
path <- file.choose()
chat <- parse_chat(path, tz = "America/New_York", verbose = TRUE)

# Check the time zone stored with the chat
attr(chat, "tz")
```

Run `OlsonNames()` for valid names. To reproduce the timestamp interpretation used before WhatsR 1.1.1, set `tz = "UTC"` when parsing.

## Date order

A date such as `03/04/2026` could mean March 4 or April 3. If WhatsR has to guess the order, it warns you and records the affected rows. Dates such as `04/04/2026` have the same meaning either way and are left out.

```r
# Check the row numbers and the two possible date orders
info <- attr(chat, "ambiguous_dates")
if (!is.null(info)) {
  print(info)
  print(chat$DateTime[info$rows])
}
```

`rows` counts from 1 in the returned data frame. `assumed` gives the order WhatsR used and `alternative` gives the other possible order. If no dates are ambiguous, `info` is `NULL`. When you know the order, set it explicitly. For example, use the following for a US English export with the month first.

```r
chat <- parse_chat(
  path,
  language = "en-US",
  date_order = "mdy",
  tz = "America/New_York"
)
```

## Compare chats across time zones

Plots and summaries use the chat’s time zone by default. For older data, WhatsR checks the `DateTime` column and falls back to UTC.

To compare daily routines, leave each chat in its own time zone. To see when people were active at the same time, choose one zone for both chats.

```r
plot_messages(chat, plot = "heatmap")              # New York time
plot_messages(chat, plot = "heatmap", tz = "UTC")  # Same messages in UTC
summarize_chat(chat, tz = "UTC")
```

The override applies to that call’s filters, calendar days and labels. It preserves the saved time zone and elapsed reply times.

For `starttime` and `endtime`, use `YYYY-MM-DD` or `YYYY-MM-DD HH:MM`. A date alone means midnight at the start of that day. Both endpoints are inclusive. For example, an end time of `15:30` includes a message at `15:30:00` and excludes one at `15:30:01`. WhatsR rejects times skipped when clocks move forward and uses the later occurrence when an hour repeats.

---

[← Setup](setup.md) | [Explore chats →](explore-chats.md)
