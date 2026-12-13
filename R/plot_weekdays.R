chat_weekday_names <- c("Sunday", "Monday", "Tuesday", "Wednesday",
                        "Thursday", "Friday", "Saturday")

chat_weekday <- function(utc) {
  chat_weekday_names[utc$wday + 1L]
}

heatmap_weekday <- function(day) {
  factor(day, levels = chat_weekday_names[c(1L, 7:2)])
}
