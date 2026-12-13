# WhatsR 1.0.7

- Added individual WhatsApp mentions to parsed chats. Anonymized mentions use the same participant labels as anonymized senders. Use `plot_network(network_type = "mention")` for directed mention counts.

- Added localized group notice templates from 482 native Android and iPhone exports. The group corpus checks all message boundaries, timestamps, system notices, media records, and locations against the captured conversation.
- Added `create_chatlog(chat_type = "group")` for realistic group fixtures across the recorded locales. The generator preserves the existing fixture defaults.
- Recognized extensionless attachments and named location shares on both platforms. Improved Android handling of quoted timestamps and group names that contain the header separator.

- Added iPhone parsing and fixture generation for 60 recorded system language settings. The parser supports localized clocks, nine date layouts, captioned and omitted attachments, and one-to-one WhatsApp System Messages. The new `date_format` argument to `create_chatlog()` selects an iPhone date layout.

- Added Android parsing profiles for 82 observed system locale settings, including localized date and clock layouts, attachment markers, and one-to-one system notices.
- Added evidence-based Android fixture generation to `create_chatlog()`. The generator rejects locale and clock combinations absent from the reference exports.

- Removed the Java requirement by implementing lexical dispersion with existing R dependencies.

- Made weekday heatmaps independent of the session locale and removed the anytime and mgsub dependencies.
- Improved plot readability, handling of empty selections, and interactive reply network navigation.
- Added export-wide date order detection for Android and iOS and restricted anonymized URLs to domains.
- Improved synthetic chat generation, consent fixtures, and input validation.
- Added compact console output for chat summaries and corrected Unicode emoji dictionary parsing.

# WhatsR 1.0.6

- Updated parser to handle new chat log export document structure across all supported OS and languages
- Updated RegExes for detecting new or changed WhatsApp System Messages
- Added new system message detection RegExes for `MetaAI` chat bot inclusion in chats
- Updated Regex for detecting timestamps, especially German AM/PM translations
- Added and updated some minor, group-specific WhatsApp System Messages in `languages.csv`
- Accounted for multiple versions of "this chat is encrypted" start message in `languages.csv`

# WhatsR 1.0.5

- Fixed some issues with `plot_network()` for recipient names including space characters
- Switched to `leaflet` for `plot_locations()` for better interactivity

# WhatsR 1.0.4

- Updated Regexes, tests, and testing files to new WhatsApp document structure
- Renamed `plot_location()` to `plot_locations()`

# WhatsR 1.0.2

- Temporarily removed `plot_locations()` functions until updated `ggmap` version becomes available on CRAN
- Added `stringi::stri_enc_tonative()` in tests and examples to avoid character encoding issues
- Fixed a bug in all heatmaps where width could be displayed incorrectly by adding `width = n` parameter
- Corrected spelling in all functions and test files (e.g., "anonymize")
- Converted `download_emoji()` function to rely on unicode websites instead of Emojipedia
- Added code to remove NAs before passing objects to `ggplot2` to remove warnings
- Ordering dataframes by `TimeOrder` column for plotting functions
- Fixed issue in `plot_network()` by using `dplyr::desc()` instead of `stats::dist()`

# WhatsR 1.0.1

- First CRAN release

# WhatsR 1.0.0

- Initial release of WhatsR
- Included citation
- Removed local timezone dependency and switched to UTC conversions
