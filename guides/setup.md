[Overview](../README.md) | **Setup** | [Languages & Timestamps](languages-and-timestamps.md) | [Explore chats](explore-chats.md) | [Visualization](visualization.md) | [Data Donations](data-donations.md)

# Setup

## Install WhatsR

Use [R 4.3 or later](https://cran.r-project.org/). On Windows, install the matching [Rtools](https://cran.r-project.org/bin/windows/Rtools/) if R needs to compile packages from source.

```r
# Install the published version from CRAN
install.packages("WhatsR")
```

To use the development version from GitHub instead, run the following in R.

```r
# Install devtools only if needed
if (!requireNamespace("devtools", quietly = TRUE)) {
  install.packages("devtools")
}

devtools::install_github("gesiscss/WhatsR")
```

## Try a simulated chat

`create_chatlog()` stops if the file already exists. To generate another chat, change `chatname` below.

```r
library(WhatsR)

# Save a synthetic chat in your working directory
chatname <- "Simulated_WhatsR_chatlog"
messages <- create_chatlog(language = "english", chatname = chatname)

# Read the chat and inspect the first few messages
chat <- parse_chat(paste0(chatname, ".txt"))
head(chat[c("DateTime", "Sender", "Message")])

# Compare message counts by sender
plot_messages(chat, plot = "bar", exclude_sm = TRUE)
```

To plot emoji, use the AGG graphics device from `ragg`. In RStudio, choose **AGG** as the graphics backend in **Global Options**.

```r
# Show the most frequent emoji
plot_emoji(chat, plot = "bar")
```

## Open your own chat

Follow WhatsApp’s export instructions for [Android](https://faq.whatsapp.com/1180414079177245/?cms_platform=android&locale=en_US) or [iPhone](https://faq.whatsapp.com/1180414079177245/?cms_platform=iphone&locale=en_US). Save the TXT or ZIP file on your computer. You can also pass a folder containing a single export.

```r
# Choose your export and set the phone's time zone at export
chat <- parse_chat(file.choose(), tz = "Europe/Berlin")
summarize_chat(chat)
```

WhatsApp exports do not reliably include the time zone. If the phone used a different zone, replace `"Europe/Berlin"` with its [time zone](languages-and-timestamps.md).

---

[← Overview](../README.md) | [Languages & Timestamps →](languages-and-timestamps.md)
