library(tidyverse)
library(ggiraph)

# ==================================================
# MARGINALIA — STATISTICS HELPERS
# ==================================================


# --------------------------------------------------
# 1. Prepare shared reading statistics
# --------------------------------------------------

prepare_statistics <- function() {

  books <- read_csv(
    "data/books.csv",
    show_col_types = FALSE
  ) |>
    mutate(
      date_started = as.Date(date_started),
      date_finished = as.Date(date_finished)
    )

  reading_log <- read_csv(
    "data/reading_log.csv",
    col_types = cols(
      book_id = col_character(),
      date = col_date(),
      page_reached = col_integer()
    )
  )

  book_progress <- calculate_book_progress(
    books,
    reading_log
  )

  # Dates with actual reading-log entries

  recorded_dates <- sort(
    unique(
      reading_log$date[!is.na(reading_log$date)]
    )
  )

  # ------------------------------------------------
  # Daily reading totals
  # ------------------------------------------------

  if (nrow(book_progress) > 0) {

    daily_totals <- book_progress |>
      group_by(date) |>
      summarise(
        pages_read = if (anyNA(pages_read)) {
          NA_integer_
        } else {
          sum(pages_read)
        },
        .groups = "drop"
      )

    daily_reading <- daily_totals |>
      complete(
        date = seq.Date(
          min(daily_totals$date),
          max(daily_totals$date),
          by = "day"
        ),
        fill = list(pages_read = 0L),
        explicit = FALSE
      ) |>
      arrange(date)

  } else {

    daily_reading <- tibble(
      date = as.Date(character()),
      pages_read = integer()
    )

  }

  # ------------------------------------------------
  # Summary statistics
  # ------------------------------------------------

  books_reading <- sum(
    books$status == "Reading",
    na.rm = TRUE
  )

  books_finished <- sum(
    books$status == "Finished",
    na.rm = TRUE
  )

  completed_pages <- books |>
    filter(
      status == "Finished",
      !is.na(total_pages)
    ) |>
    summarise(
      total = sum(total_pages),
      .groups = "drop"
    ) |>
    pull(total)

  pages_logged <- sum(
    daily_reading$pages_read,
    na.rm = TRUE
  )

  reading_days <- sum(
    daily_reading$pages_read > 0,
    na.rm = TRUE
  )

  calendar_days <- nrow(daily_reading)

  average_daily <- if (calendar_days > 0) {
    round(pages_logged / calendar_days, 1)
  } else {
    NA_real_
  }

  average_reading_day <- if (reading_days > 0) {
    round(pages_logged / reading_days, 1)
  } else {
    NA_real_
  }

  # ------------------------------------------------
  # Recent daily reading activity
  # ------------------------------------------------

  recent_reading <- if (nrow(daily_reading) > 0) {

    daily_reading |>
      filter(date >= max(date) - 29)

  } else {

    daily_reading

  }

  date_breaks <- if (nrow(recent_reading) == 0) {

    as.Date(character())

  } else if (nrow(recent_reading) <= 7) {

    recent_reading$date

  } else {

    seq.Date(
      from = min(recent_reading$date),
      to = max(recent_reading$date),
      by = "1 week"
    )

  }

  # ------------------------------------------------
  # Monthly reading activity
  # ------------------------------------------------

  monthly_activity_dates <- c(
    reading_log$date,
    books$date_finished
  )

  monthly_activity_dates <- monthly_activity_dates[
    !is.na(monthly_activity_dates)
  ]

  month_sequence <- if (
    length(monthly_activity_dates) > 0
  ) {

    seq.Date(
      from = lubridate::floor_date(
        min(monthly_activity_dates),
        "month"
      ),
      to = lubridate::floor_date(
        max(monthly_activity_dates),
        "month"
      ),
      by = "month"
    ) |>
      tail(12)

  } else {

    as.Date(character())

  }

  month_breaks <- if (length(month_sequence) > 0) {

    unique(c(
      month_sequence[
        seq(
          1,
          length(month_sequence),
          by = if (
            length(month_sequence) > 6
          ) 2 else 1
        )
      ],
      tail(month_sequence, 1)
    ))

  } else {

    as.Date(character())

  }

  # Monthly pages recorded

  monthly_reading <- tibble(
    month = month_sequence
  ) |>
    left_join(
      daily_reading |>
        mutate(
          month = lubridate::floor_date(
            date,
            "month"
          )
        ) |>
        group_by(month) |>
        summarise(
          reading_days = sum(
            pages_read > 0,
            na.rm = TRUE
          ),
          pages_read = sum(
            pages_read,
            na.rm = TRUE
          ),
          .groups = "drop"
        ),
      by = "month"
    ) |>
    mutate(
      pages_read = replace_na(
        pages_read,
        0L
      ),
      reading_days = replace_na(
        reading_days,
        0L
      )
    )

  # Books completed each month

  completed_by_month <- tibble(
    month = month_sequence
  ) |>
    left_join(
      books |>
        filter(
          status == "Finished",
          !is.na(date_finished)
        ) |>
        mutate(
          month = lubridate::floor_date(
            date_finished,
            "month"
          )
        ) |>
        arrange(date_finished, title) |>
        group_by(month) |>
        summarise(
          books_finished = n(),
          book_titles = paste(
            title,
            collapse = "\n"
          ),
          .groups = "drop"
        ),
      by = "month"
    ) |>
    mutate(
      books_finished = replace_na(
        books_finished,
        0L
      ),
      book_titles = replace_na(
        book_titles,
        ""
      )
    )

  # ------------------------------------------------
  # Return all shared statistics
  # ------------------------------------------------

  list(

    books_reading = books_reading,
    books_finished = books_finished,

    completed_pages = completed_pages,
    pages_logged = pages_logged,

    reading_days = reading_days,
    calendar_days = calendar_days,

    average_daily = average_daily,
    average_reading_day = average_reading_day,

    daily_reading = daily_reading,
    recorded_dates = recorded_dates,
    recent_reading = recent_reading,

    monthly_reading = monthly_reading,
    completed_by_month = completed_by_month,

    date_breaks = date_breaks,
    month_breaks = month_breaks

  )
}


# --------------------------------------------------
# 2. Shared chart color palettes
# --------------------------------------------------

stats_palette <- function(dark = FALSE) {

  if (dark) {

    list(
      background = "#181d1b",
      text = "#f0efe9",
      muted = "#b2bbb3",
      grid = "#39443c",
      accent = "#a8c1aa"
    )

  } else {

    list(
      background = "#f8f6f2",
      text = "#2d342f",
      muted = "#657069",
      grid = "#e5dfd6",
      accent = "#4f6b59"
    )

  }
}


# --------------------------------------------------
# 3. Shared chart theme
# --------------------------------------------------

stats_theme <- function(dark = FALSE) {

  palette <- stats_palette(dark)

  theme_minimal(
    base_size = 12,
    base_family = "sans"
  ) +
    theme(

      plot.background = element_rect(
        fill = palette$background,
        color = NA
      ),

      panel.background = element_rect(
        fill = palette$background,
        color = NA
      ),

      panel.grid.major.x = element_blank(),

      panel.grid.major.y = element_line(
        color = palette$grid,
        linewidth = 0.4
      ),

      panel.grid.minor = element_blank(),

      axis.text = element_text(
        color = palette$muted,
        size = 12
      ),

      axis.title.y = element_text(
        color = palette$text,
        size = 12,
        margin = margin(r = 12)
      ),

      axis.title.x = element_blank(),

      plot.margin = margin(
        t = 14,
        r = 20,
        b = 14,
        l = 10
      )

    )
}


# --------------------------------------------------
# 4. Recent daily reading chart
# --------------------------------------------------

plot_daily_reading <- function(
    data,
    lang = "en",
    dark = FALSE
) {

  if (nrow(data$recent_reading) == 0) {
    return(NULL)
  }

  palette <- stats_palette(dark)

  plot_data <- data$recent_reading |>
    mutate(
      tooltip = paste0(
        m_date(date, lang, style = "short"),
        "\n",
        if (lang == "fr") {
          "Pages consignées : "
        } else {
          "Pages logged: "
        },
        m_number(pages_read, lang)
      ),
      data_id = as.character(date)
    )

  ggplot(
    plot_data,
    aes(x = date, y = pages_read)
  ) +

    geom_col_interactive(
      aes(
        tooltip = tooltip,
        data_id = data_id
      ),
      fill = palette$accent,
      width = 0.72
    ) +

    scale_x_date(
      breaks = data$date_breaks,
      labels = function(x) {
        m_date(x, lang, style = "short")
      }
    ) +

    scale_y_continuous(
      breaks = scales::breaks_pretty(n = 4),
      labels = function(x) {
        m_number(x, lang)
      },
      expand = expansion(
        mult = c(0, 0.13)
      )
    ) +

    labs(
      x = NULL,
      y = if (lang == "fr") {
        "Pages lues"
      } else {
        "Pages read"
      }
    ) +

    stats_theme(dark)
}


# --------------------------------------------------
# 5. Monthly reading chart
# --------------------------------------------------

plot_monthly_reading <- function(
    data,
    lang = "en",
    dark = FALSE
) {

  if (nrow(data$monthly_reading) == 0) {
    return(NULL)
  }

  palette <- stats_palette(dark)

  plot_data <- data$monthly_reading |>
    mutate(
      tooltip = paste0(
        m_date(month, lang, style = "month"),
        "\n",
        if (lang == "fr") {
          "Pages consignées : "
        } else {
          "Pages logged: "
        },
        m_number(pages_read, lang),
        "\n",
        if (lang == "fr") {
          "Journées de lecture : "
        } else {
          "Reading days: "
        },
        m_number(reading_days, lang)
      ),
      data_id = as.character(month)
    )

  ggplot(
    plot_data,
    aes(x = month, y = pages_read)
  ) +

    geom_col_interactive(
      aes(
        tooltip = tooltip,
        data_id = data_id
      ),
      fill = palette$accent,
      width = 20
    ) +

    scale_x_date(
      breaks = data$month_breaks,
      labels = function(x) {
        m_date(x, lang, style = "month")
      },
      expand = expansion(
        add = c(17, 17)
      )
    ) +

    scale_y_continuous(
      breaks = scales::breaks_pretty(n = 4),
      labels = function(x) {
        m_number(x, lang)
      },
      expand = expansion(
        mult = c(0, 0.13)
      )
    ) +

    labs(
      x = NULL,
      y = m_text("pages_logged", lang)
    ) +

    stats_theme(dark) +

    theme(
      axis.text.x = element_text(
        angle = if (
          length(data$month_breaks) > 6L
        ) 25 else 0,

        hjust = if (
          length(data$month_breaks) > 6L
        ) 1 else 0.5
      )
    )
}


# --------------------------------------------------
# 6. Monthly book completions chart
# --------------------------------------------------

plot_monthly_completions <- function(
    data,
    lang = "en",
    dark = FALSE
) {

  if (nrow(data$completed_by_month) == 0) {
    return(NULL)
  }

  palette <- stats_palette(dark)

  max_completed <- max(
    1L,
    data$completed_by_month$books_finished,
    na.rm = TRUE
  )

  plot_data <- data$completed_by_month |>
    mutate(
      tooltip = paste0(
        m_date(month, lang, style = "month"),
        "\n",
        if (lang == "fr") {
          "Livres terminés : "
        } else {
          "Books completed: "
        },
        m_number(books_finished, lang),
        if_else(
          book_titles == "",
          "",
          paste0(
            "\n\n",
            book_titles
          )
        )
      ),
      data_id = as.character(month)
    )

  ggplot(
    plot_data,
    aes(x = month, y = books_finished)
  ) +

    geom_col_interactive(
      aes(
        tooltip = tooltip,
        data_id = data_id
      ),
      fill = palette$accent,
      width = 20
    ) +

    scale_x_date(
      breaks = data$month_breaks,
      labels = function(x) {
        m_date(x, lang, style = "month")
      },
      expand = expansion(
        add = c(17, 17)
      )
    ) +

    scale_y_continuous(
      breaks = seq.int(
        0L,
        max_completed
      ),
      labels = function(x) {
        m_number(x, lang)
      },
      expand = expansion(
        mult = c(0, 0.15)
      )
    ) +

    labs(
      x = NULL,
      y = m_text("books_completed", lang)
    ) +

    stats_theme(dark) +

    theme(
      axis.text.x = element_text(
        angle = if (
          length(data$month_breaks) > 6L
        ) 25 else 0,

        hjust = if (
          length(data$month_breaks) > 6L
        ) 1 else 0.5
      )
    )
}


# --------------------------------------------------
# 7. Display charts or localized empty-state message
# --------------------------------------------------

show_stats_plot <- function(
    plot,
    lang = "en"
) {

  if (is.null(plot)) {

    cat(
      '\n<p class="stats-empty">',
      m_text("empty_chart", lang),
      '</p>\n\n',
      sep = ""
    )

  } else {

    print(plot)

  }
}


# --------------------------------------------------
# 8. Display interactive statistics charts
# --------------------------------------------------

show_interactive_stats_plot <- function(
    plot,
    lang = "en",
    dark = FALSE,
    width = 8.5,
    height = 3.3
) {

  if (is.null(plot)) {
    return(htmltools::tags$p(
      class = "stats-empty",
      m_text("empty_chart", lang)
    ))
  }

  palette <- stats_palette(dark)

  girafe(
    ggobj = plot,
    width_svg = width,
    height_svg = height,
    options = list(

      opts_hover(
        css = "opacity: 0.75;"
      ),

      opts_tooltip(
        css = paste0(
          "background-color:", palette$background, ";",
          "color:", palette$text, ";",
          "border:1px solid ", palette$grid, ";",
          "border-radius:8px;",
          "padding:10px 14px;",
          "font-family:sans-serif;",
          "font-size:13px;",
          "line-height:1.5;",
          "white-space:pre-line;",
          "box-shadow:0 4px 12px rgba(0,0,0,0.12);"
        ),
        opacity = 1
      ),

      opts_toolbar(
        hidden = c("zoom", "selection", "save")
      ),

      opts_sizing(
        rescale = TRUE,
        width = 1
      )

    )
  )
}


# --------------------------------------------------
# 9. Cumulative reading chart
# --------------------------------------------------

plot_cumulative_reading <- function(
    data,
    lang = "en",
    dark = FALSE
) {

  if (nrow(data$daily_reading) == 0) {
    return(NULL)
  }

  palette <- stats_palette(dark)

  plot_data <- data$daily_reading |>
    arrange(date) |>
    mutate(
      cumulative_pages = cumsum(
        replace_na(pages_read, 0L)
      ),
      daily_label = if_else(
        is.na(pages_read),
        if (lang == "fr") {
          "Inconnu"
        } else {
          "Unknown"
        },
        m_number(pages_read, lang)
      ),
      tooltip = paste0(
        m_date(date, lang, style = "short"),
        "\n",
        if (lang == "fr") {
          "Pages consignées ce jour : "
        } else {
          "Pages logged that day: "
        },
        daily_label,
        "\n",
        if (lang == "fr") {
          "Total cumulatif : "
        } else {
          "Cumulative total: "
        },
        m_number(cumulative_pages, lang)
      ),
      data_id = as.character(date)
    )

  ggplot(
    plot_data,
    aes(x = date, y = cumulative_pages)
  ) +

    geom_line(
      color = palette$accent,
      linewidth = 0.9
    ) +

    geom_point_interactive(
      aes(
        tooltip = tooltip,
        data_id = data_id
      ),
      color = palette$accent,
      size = 1.8
    ) +

    scale_x_date(
      breaks = scales::breaks_pretty(n = 5),
      labels = function(x) {
        m_date(x, lang, style = "short")
      }
    ) +

    scale_y_continuous(
      breaks = scales::breaks_pretty(n = 5),
      labels = function(x) {
        m_number(x, lang)
      },
      limits = c(0, NA),
      expand = expansion(
        mult = c(0, 0.08)
      )
    ) +

    labs(
      x = NULL,
      y = if (lang == "fr") {
        "Pages cumulées"
      } else {
        "Cumulative pages"
      }
    ) +

    stats_theme(dark)
}


# --------------------------------------------------
# 10. Reading calendar data
# --------------------------------------------------

prepare_reading_calendar <- function(data) {

  if (nrow(data$daily_reading) == 0) {
    return(NULL)
  }

  calendar_end <- Sys.Date()

  current_week <- lubridate::floor_date(
    calendar_end,
    unit = "week",
    week_start = 1
  )

  calendar_start <- current_week - 12L * 7L

  tibble(
    date = seq.Date(
      calendar_start,
      current_week + 6L,
      by = "day"
    )
  ) |>
    left_join(
      data$daily_reading,
      by = "date"
    ) |>
    mutate(

      recorded = date %in% data$recorded_dates,

      week = lubridate::floor_date(
        date,
        unit = "week",
        week_start = 1
      ),

      weekday = lubridate::wday(
        date,
        week_start = 1
      ),

      reading_state = case_when(
        date > calendar_end ~ "future",
        !recorded ~ "unrecorded",
        is.na(pages_read) ~ "unknown",
        pages_read == 0 ~ "zero",
        pages_read > 0 ~ "positive",
        TRUE ~ "unknown"
      )

    )
}


# --------------------------------------------------
# 11. Reading calendar heatmap
# --------------------------------------------------

plot_reading_calendar <- function(
    data,
    lang = "en",
    dark = FALSE
) {

  calendar <- prepare_reading_calendar(data)

  if (is.null(calendar)) {
    return(NULL)
  }

  palette <- stats_palette(dark)

  # Calendar-specific color palettes

  if (dark) {

    unrecorded_fill <- "#29322d"
    unknown_fill <- "#626b64"
    zero_fill <- "#405247"
    low_fill <- "#506e58"
    high_fill <- "#c2dfbd"

  } else {

    unrecorded_fill <- "#e9e5df"
    unknown_fill <- "#b3b5b0"
    zero_fill <- "#cbd6c9"
    low_fill <- "#a9c1a4"
    high_fill <- "#304a40"

  }

  # Localized weekday labels

  weekday_labels <- if (lang == "fr") {

    c(
      "Lun.",
      "Mar.",
      "Mer.",
      "Jeu.",
      "Ven.",
      "Sam.",
      "Dim."
    )

  } else {

    c(
      "Mon",
      "Tue",
      "Wed",
      "Thu",
      "Fri",
      "Sat",
      "Sun"
    )

  }

  # Prepare localized tooltips

  plot_data <- calendar |>
    filter(reading_state != "future") |>
    mutate(

      activity_label = case_when(

        reading_state == "unrecorded" ~
          if (lang == "fr") {
            "Aucune entrée"
          } else {
            "No entry"
          },

        reading_state == "unknown" ~
          if (lang == "fr") {
            "Nombre de pages inconnu"
          } else {
            "Unknown page count"
          },

        TRUE ~ paste0(
          if (lang == "fr") {
            "Pages consignées : "
          } else {
            "Pages logged: "
          },
          m_number(pages_read, lang)
        )

      ),

      tooltip = paste0(
        m_date(date, lang, style = "short"),
        "\n",
        activity_label
      ),

      data_id = as.character(date)

    )

  # Separate non-positive and positive reading dates

  neutral_data <- plot_data |>
    filter(reading_state != "positive") |>
    mutate(
      tile_fill = case_when(
        reading_state == "unrecorded" ~
          unrecorded_fill,
        reading_state == "unknown" ~
          unknown_fill,
        reading_state == "zero" ~
          zero_fill
      )
    )

  positive_data <- plot_data |>
    filter(reading_state == "positive")

  # Label every second week

  week_breaks <- sort(
    unique(calendar$week)
  )

  week_breaks <- week_breaks[
    seq.int(
      1L,
      length(week_breaks),
      by = 2L
    )
  ]

  # Establish a positive reading scale

  max_pages <- max(
    c(1L, positive_data$pages_read),
    na.rm = TRUE
  )

  # Construct the calendar

  ggplot() +

    geom_tile_interactive(
      data = neutral_data,
      aes(
        x = week,
        y = weekday,
        tooltip = tooltip,
        data_id = data_id
      ),
      fill = neutral_data$tile_fill,
      width = 6.2,
      height = 0.88
    ) +

    geom_tile_interactive(
      data = positive_data,
      aes(
        x = week,
        y = weekday,
        fill = pages_read,
        tooltip = tooltip,
        data_id = data_id
      ),
      width = 6.2,
      height = 0.88
    ) +

    scale_fill_gradient(
      low = low_fill,
      high = high_fill,
      limits = c(0, max_pages),

      breaks = scales::breaks_pretty(n = 7),

      name = if (lang == "fr") {
        "Pages consignées"
      } else {
        "Pages logged"
      },

      labels = function(x) {
        m_number(x, lang)
      },

      guide = guide_colourbar(
        direction = "horizontal",
        title.position = "top",
        title.hjust = 0.5,
        barwidth = grid::unit(3.2, "inches"),
        barheight = grid::unit(0.14, "inches")
      )
    ) +

    scale_x_date(
      breaks = week_breaks,
      labels = function(x) {
        m_date(x, lang, style = "short")
      },
      limits = range(calendar$week) + c(-4, 4),
      expand = expansion(mult = 0)
    ) +

    scale_y_reverse(
      breaks = 1:7,
      labels = weekday_labels,
      limits = c(7.5, 0.5),
      expand = expansion(mult = 0)
    ) +

    labs(
      x = NULL,
      y = NULL
    ) +

    stats_theme(dark) +

    theme(

      panel.grid = element_blank(),

      axis.text.x = element_text(
        size = 11
      ),

      axis.text.y = element_text(
        size = 11
      ),

      legend.position = "bottom",

      legend.title = element_text(
        color = palette$text,
        size = 11
      ),

      legend.text = element_text(
        color = palette$muted,
        size = 10
      ),

      legend.background = element_rect(
        fill = palette$background,
        color = NA
      ),

      legend.key = element_rect(
        fill = palette$background,
        color = NA
      ),

      legend.margin = margin(
        t = 6,
        r = 0,
        b = 0,
        l = 0
      )

    )
}
