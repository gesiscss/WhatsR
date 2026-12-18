[Overview](../README.md) | [Setup](setup.md) | [Languages & Timestamps](languages-and-timestamps.md) | [Explore chats](explore-chats.md) | [Visualization](visualization.md) | **Data Donations**

# Data Donations

[ChatDashboard](https://github.com/gesiscss/ChatDashboard#readme) is a Shiny app for researchers who want to collect WhatsApp chat data with participants’ consent. It runs WhatsR in each participant’s browser, where they can review the chat and choose which rows and columns to donate.

By default, the donation excludes columns such as sender names, message text and full links. After the participant confirms their selection, the browser encrypts it and sends it to your study server. You download the encrypted donations and decrypt them locally in R.

If you also collect survey responses, you can pass a study ID from the survey to ChatDashboard and use it to match each donation to the corresponding response.

For exports **with media**, increase `max_file_mib` in ChatDashboard’s `app.R` if you expect ZIP files larger than 50 MiB.

## Open a decrypted donation

ChatDashboard’s default donations use the same column names as `parse_chat(anonymize = TRUE)`. For example, `Sender` contains pseudonyms and `URL` contains domains.

```r
# Replace the path with the location of your decrypted file
chat <- readRDS("Decrypted/donation.rds")

# Check which columns the participant shared
names(chat)
WhatsR::summarize_chat(chat)

# Plot message counts when timestamps and senders are available
if (all(c("DateTime", "Sender") %in% names(chat))) {
  WhatsR::plot_messages(chat)
}
```

With all 12 default columns, you can also run `WhatsR::explore_chat(chat)`. Missing columns limit which analyses are possible. For example, word clouds require individual words, which default donations exclude.

If a study allows original columns, check the [ChatDashboard data dictionary](https://github.com/gesiscss/ChatDashboard/blob/master/docs/study-preparation.md#data-dictionary) first. In these studies, `Sender` holds original names and `Sender_anon` holds pseudonyms. Older donations with names such as `Timestamp` and `Sender_anonymized` need renaming before use with WhatsR.

---

[← Visualization](visualization.md)
