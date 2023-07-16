# and_candles_for_all.R

library(plotly)
library(dplyr)
library(data.table)
library(lubridate)

# ============================================================================
# CONFIGURATION
# ============================================================================

theme_config <- list(
  
  palette = list(
    success = "#2E7D32",
    failure = "#C62828",
    median = "#424242",
    border = "#616161",
    grid = "#EEEEEE",
    background = "#FFFFFF",
    paper = "#FFFFFF",
    text_primary = "#212121",
    text_secondary = "#616161"
  ),
  
  transparency = list(
    bar_success = 0.75,
    bar_failure = 0.70,
    outlier = 0.35,
    hover_guide = 0
  ),
  
  typography = list(
    family = "Courier New",
    title = 16,
    subtitle = 13,
    axis_label = 14,
    axis_tick = 12,
    tooltip = 11
  ),
  
  dimensions = list(
    box_width = 0.75,
    median_stroke = 2,
    outline_stroke = 1,
    grid_stroke = 1,
    outlier_point_size = 5,
    hover_point_size = 14
  ),
  
  spacing = list(
    margin_top = 20,
    margin_bottom = 80,
    margin_left = 70,
    margin_right = 20,
    subplot_height_ratio = c(0.25, 0.75)
  ),
  
  parameters = list(
    time_intervals = 25,
    quantile_lower = 0.0,
    quantile_upper = 0.95,
    y_axis_scale_factor = 1.15,
    outlier_detection_quantile = 0.95
  )
)

# ============================================================================
# UTILITY FUNCTIONS
# ============================================================================

#' Validate and normalize input data schema
#' @param data Input dataframe
#' @return Normalized dataframe with standard column names
validate_input_data <- function(data) {
  df <- as.data.frame(data)
  
  # Standardize column names
  names(df) <- tolower(names(df))
  
  if ("label" %in% names(df) && !("group" %in% names(df))) {
    df <- df %>% rename(group = label)
  }
  
  if ("elapsed" %in% names(df) && !("response" %in% names(df))) {
    df <- df %>% rename(response = elapsed)
  }
  
  required_cols <- c("timestamp", "group", "response", "success")
  missing <- setdiff(required_cols, names(df))
  
  if (length(missing) > 0) {
    stop(sprintf("Missing required columns: %s", paste(missing, collapse = ", ")))
  }
  
  return(df)
}

#' Check timestamp validity
#' @param timestamps Vector of timestamps
#' @return Logical vector indicating valid timestamps
is_valid_timestamp <- function(timestamps) {
  !is.na(timestamps) & is.finite(as.numeric(timestamps))
}

#' Compute time interval statistics
#' @param data Input dataframe with response times and success indicators
#' @param intervals_qty Number of time intervals to create
#' @param ts_bounds Global timestamp boundaries
#' @param lower_q Lower quantile for box construction
#' @param upper_q Upper quantile for box construction
#' @return List containing computed statistics and outliers
compute_statistics <- function(data, intervals_qty, timestamps_bounds, lower_quantile, upper_quantile) {
  setDT(data)
  
  breaks <- seq(timestamps_bounds[1], timestamps_bounds[2] + 1, length.out = intervals_qty + 1)
  data[, time_bin := cut(timestamp, breaks = breaks, include.lowest = TRUE)]
  
  # Ensure complete grid for all group-interval combinations
  all_groups <- unique(data$group)
  all_bins <- levels(data$time_bin)
  complete_grid <- CJ(group = all_groups, time_bin = all_bins)
  
  stats_by_group_and_interval <- data[, {
    valid_responses <- response[!is.na(response)]
    n_obs <- length(valid_responses)
    
    if (n_obs == 0) {
      list(
        q_lower = NA_real_, q_upper = NA_real_, median = NA_real_,
        min = NA_real_, max = NA_real_, pct_success = 0, pct_failure = 0,
        n_samples = 0L, threshold_pct = NA_real_
      )
    } else {
      success_vals <- success[!is.na(response)]
      
      list(
        q_lower = as.numeric(quantile(valid_responses, lower_quantile, na.rm = TRUE)),
        q_upper = as.numeric(quantile(valid_responses, upper_quantile, na.rm = TRUE)),
        median = as.numeric(median(valid_responses, na.rm = TRUE)),
        min = min(valid_responses),
        max = max(valid_responses),
        pct_success = if (length(success_vals) > 0) mean(success_vals == TRUE, na.rm = TRUE) else 0,
        pct_failure = if (length(success_vals) > 0) mean(success_vals == FALSE, na.rm = TRUE) else 0,
        n_samples = n_obs,
        threshold_pct = as.numeric(quantile(valid_responses, upper_quantile, na.rm = TRUE))
      )
    }
  }, by = .(group, time_bin)]
  
  # Merge with complete grid to fill gaps
  stats_by_group_and_interval <- merge(complete_grid, stats_by_group_and_interval, by = c("group", "time_bin"), all.x = TRUE)
  
  # Fill missing values
  stats_by_group_and_interval[is.na(n_samples), `:=`(
    q_lower = NA_real_, q_upper = NA_real_, median = NA_real_,
    min = NA_real_, max = NA_real_, pct_success = 0, pct_failure = 0,
    n_samples = 0L, threshold_pct = NA_real_
  )]
  
  # Identify outliers (values exceeding upper quantile)
  threshold_map <- stats_by_group_and_interval[, .(group, time_bin, threshold_pct)]
  data_with_threshold <- merge(data, threshold_map, by = c("group", "time_bin"), all.x = TRUE)
  outliers <- data_with_threshold[!is.na(response) & !is.na(threshold_pct) & response > threshold_pct]
  
  if (nrow(outliers) == 0) {
    outliers <- data.table(
      group = character(), time_bin = factor(levels = all_bins),
      response = numeric(), success = logical(), timestamp = as.POSIXct(character())
    )
  }
  
  return(list(stats = stats_by_group_and_interval, outliers = outliers))
}

# ============================================================================
# VISUALIZATION BUILDING
# ============================================================================

#' Add candlestick elements to plotly figure
#' @param fig Plotly figure object
#' @param stat_row Statistics row (single interval)
#' @param x_position X-axis position
#' @param theme Theme configuration
#' @return Updated plotly figure
add_candlestick <- function(fig, stat_row, x_position, theme) {
  if (is.na(stat_row$q_lower) || is.na(stat_row$q_upper)) {
    return(fig)
  }
  
  success_height <- (stat_row$q_upper - stat_row$q_lower) * stat_row$pct_success
  failure_height <- (stat_row$q_upper - stat_row$q_lower) * stat_row$pct_failure
  
  # Success segment
  if (stat_row$pct_success > 0) {
    
    # Invisible hover guide points
    hover_y <- seq(stat_row$q_lower, stat_row$q_lower + success_height, length.out = 10)
    fig <- fig %>% add_trace(
      type = "scatter", mode = "markers",
      x = rep(x_position, length(hover_y)), y = hover_y,
      marker = list(
        size = theme$dimensions$hover_point_size,
        color = theme$palette$success,
        opacity = theme$transparency$hover_guide
      ),
      showlegend = FALSE, hovertemplate = stat_row$hover_text,
      hoverlabel = list(namelength = 0),
      name = "Success"
    )
  }
  
  fig <- fig %>% add_trace(
    type = "bar", x = x_position, y = success_height,
    base = stat_row$q_lower, width = theme$dimensions$box_width,
    marker = list(
      color = theme$palette$success,
      opacity = theme$transparency$bar_success,
      line = list(width = 0)
    ),
    showlegend = FALSE, hoverinfo = "skip", name = "Success"
  )
  
  # Failure segment
  if (stat_row$pct_failure > 0) {
    hover_y <- seq(stat_row$q_lower + success_height, stat_row$q_upper, length.out = 10)
    fig <- fig %>% add_trace(
      type = "scatter", mode = "markers",
      x = rep(x_position, length(hover_y)), y = hover_y,
      marker = list(
        size = theme$dimensions$hover_point_size,
        color = theme$palette$failure,
        opacity = theme$transparency$hover_guide
      ),
      showlegend = FALSE, hovertemplate = stat_row$hover_text,
      hoverlabel = list(namelength = 0),
      name = "Failure"
    )
  }
  
  fig <- fig %>% add_trace(
    type = "bar", x = x_position, y = failure_height,
    base = stat_row$q_lower + success_height, width = theme$dimensions$box_width,
    marker = list(
      color = theme$palette$failure,
      opacity = theme$transparency$bar_failure,
      line = list(width = 0)
    ),
    showlegend = FALSE, hoverinfo = "skip", name = "Failure"
  )
  
  # Median indicator
  if (!is.na(stat_row$median)) {
    fig <- fig %>% add_segments(
      x = x_position - 0.375, xend = x_position + 0.375,
      y = stat_row$median, yend = stat_row$median,
      line = list(color = theme$palette$median, width = theme$dimensions$median_stroke),
      showlegend = FALSE, hoverinfo = "skip"
    )
  }
  
  # Box outline
  box_x <- c(x_position - 0.375, x_position + 0.375, x_position + 0.375,
             x_position - 0.375, x_position - 0.375)
  box_y <- c(stat_row$q_lower, stat_row$q_lower, stat_row$q_upper,
             stat_row$q_upper, stat_row$q_lower)
  
  fig <- fig %>% add_trace(
    type = "scatter", mode = "lines",
    x = box_x, y = box_y,
    line = list(color = theme$palette$border, width = theme$dimensions$outline_stroke),
    showlegend = FALSE, hoverinfo = "skip"
  )
  
  return(fig)
}

#' Add vertical grid dividers
#' @param fig Plotly figure object
#' @param n_intervals Number of intervals
#' @param y_min Y-axis minimum
#' @param y_max Y-axis maximum
#' @param theme Theme configuration
#' @return Updated plotly figure
add_grid_dividers <- function(fig, n_intervals, y_min, y_max, theme) {
  for (i in 1:(n_intervals - 1)) {
    fig <- fig %>% add_segments(
      x = i + 0.5, xend = i + 0.5, y = y_min, yend = y_max,
      line = list(
        color = theme$palette$grid,
        width = theme$dimensions$grid_stroke,
        dash = "dot"
      ),
      showlegend = FALSE, hoverinfo = "skip"
    )
  }
  return(fig)
}

#' Add outlier points to plot
#' @param fig Plotly figure object
#' @param outlier_data Data frame of outliers
#' @param theme Theme configuration
#' @return Updated plotly figure
add_outliers <- function(fig, outlier_data, theme) {
  if (nrow(outlier_data) == 0) return(fig)
  
  success_outliers <- filter(outlier_data, success == TRUE)
  failure_outliers <- filter(outlier_data, success == FALSE)
  
  if (nrow(success_outliers) > 0) {
    fig <- fig %>% add_trace(
      type = "scatter", mode = "markers",
      x = success_outliers$x_pos, y = success_outliers$response,
      marker = list(
        color = theme$palette$success,
        size = theme$dimensions$outlier_point_size,
        opacity = theme$transparency$outlier
      ),
      showlegend = FALSE,
      hovertemplate = "<b>Outlier (Success)</b><br>Response: %{y:.0f} ms<extra></extra>"
    )
  }
  
  if (nrow(failure_outliers) > 0) {
    fig <- fig %>% add_trace(
      type = "scatter", mode = "markers",
      x = failure_outliers$x_pos, y = failure_outliers$response,
      marker = list(
        color = theme$palette$failure,
        size = theme$dimensions$outlier_point_size,
        opacity = theme$transparency$outlier
      ),
      showlegend = FALSE,
      hovertemplate = "<b>Outlier (Failure)</b><br>Response: %{y:.0f} ms<extra></extra>"
    )
  }
  
  return(fig)
}

# ============================================================================
# MAIN VISUALIZATION FUNCTION
# ============================================================================

#' Create interactive candlestick performance chart
#' @param data Input dataframe
#' @param group_filter Group identifier to visualize
#' @param theme Theme configuration list
#' @return Interactive plotly figure
create_performance_chart <- function(data, group_filter, theme = theme_config) {
  
  # Validate input
  df <- validate_input_data(data)
  valid_ts_global <- is_valid_timestamp(df$timestamp)
  
  if (!any(valid_ts_global)) {
    return(plot_ly() %>% add_annotations(
      text = "No valid timestamp data available",
      showarrow = FALSE, font = list(size = 20)
    ))
  }
  
  ts_bounds_global <- range(df$timestamp[valid_ts_global], na.rm = TRUE)
  
  # Filter to target group
  df_filtered <- df %>% filter(group == group_filter)
  
  if (nrow(df_filtered) == 0) {
    return(plot_ly() %>% add_annotations(
      text = sprintf("No data found for group: %s", group_filter),
      showarrow = FALSE, font = list(size = 20)
    ))
  }
  
  valid_ts_filtered <- is_valid_timestamp(df_filtered$timestamp)
  if (!any(valid_ts_filtered)) {
    return(plot_ly() %>% add_annotations(
      text = "No valid timestamps in selected group",
      showarrow = FALSE, font = list(size = 20)
    ))
  }
  
  df_filtered <- df_filtered[valid_ts_filtered, ]
  
  analysis <- compute_statistics(
    df_filtered,
    theme$parameters$time_intervals,
    ts_bounds_global,
    theme$parameters$quantile_lower,
    theme$parameters$quantile_upper
  )
  
  stats <- analysis$stats %>%
    filter(group == group_filter) %>%
    arrange(time_bin) %>%
    mutate(x_pos = row_number())
  
  outliers <- analysis$outliers %>%
    filter(group == group_filter) %>%
    left_join(select(stats, time_bin, x_pos), by = "time_bin")
  
  if (nrow(stats) == 0 || all(is.na(stats$q_upper))) {
    return(plot_ly() %>% add_annotations(
      text = "Insufficient valid data for visualization",
      showarrow = FALSE, font = list(size = 20)
    ))
  }
  
  time_seq <- seq(ts_bounds_global[1], ts_bounds_global[2], length.out = nrow(stats) + 1)
  time_starts <- format(time_seq[-length(time_seq)], "%H:%M:%S")
  time_ends <- format(time_seq[-1], "%H:%M:%S")
  
  stats <- stats %>% 
    mutate(
      interval_start = time_starts,
      interval_end = time_ends,
      hover_text = paste(
        sprintf("<b>Interval Start </b> %s", interval_start),
        sprintf("<b>Interval End </b> %s", interval_end),
        sprintf("<b>Samples </b> %d", n_samples),
        sprintf("<b>Success </b> %.1f%%", pct_success * 100),
        sprintf("<b>Failure </b> %.1f%%", pct_failure * 100),
        sprintf("<b>p%.0f </b> %.0f ms", theme$parameters$quantile_lower * 100, q_lower),
        sprintf("<b>Median </b> %.0f ms", median),
        sprintf("<b>p%.0f </b> %.0f ms", theme$parameters$quantile_upper * 100, q_upper),
        sep = "<br>"
      )
    )
  
  max_response <- max(stats$q_upper, na.rm = TRUE)
  if (is.na(max_response) || is.infinite(max_response)) {
    return(plot_ly() %>% add_annotations(text = "Invalid data range", showarrow = FALSE))
  }
  
  y_max_primary <- max_response * theme$parameters$y_axis_scale_factor
  
  outliers_in_view <- outliers %>%
    mutate(in_bounds = response <= y_max_primary) %>%
    filter(in_bounds == TRUE)
  
  outliers_overflow <- outliers %>%
    mutate(in_bounds = response <= y_max_primary) %>%
    filter(in_bounds == FALSE)
  
  has_overflow <- nrow(outliers_overflow) > 0
  
  if (has_overflow) {
    y_min_overflow <- min(outliers_overflow$response, na.rm = TRUE)
    y_max_overflow <- max(outliers_overflow$response, na.rm = TRUE)
  } else {
    y_min_overflow <- 0
    y_max_overflow <- 1
  }
  
  main_chart <- plot_ly()
  
  for (i in 1:nrow(stats)) {
    main_chart <- add_candlestick(main_chart, stats[i, ], stats$x_pos[i], theme)
  }
  
  main_chart <- add_outliers(main_chart, outliers_in_view, theme)
  main_chart <- add_grid_dividers(main_chart, nrow(stats), 0, y_max_primary, theme)
  
  # Format date label
  date_seq <- unique(as.Date(ts_bounds_global))
  if (length(date_seq) == 1) {
    date_labels <- format(date_seq[1], "%d %b %Y")
  } else {
    date_labels <- sprintf("%s – %s", format(min(date_seq), "%d"), format(max(date_seq), "%d %b %Y"))
  }
  
  main_chart <- main_chart %>% layout(
    xaxis = list(
      title = list(text = "Time Interval", font = list(size = theme$typography$axis_label, family = theme$typography$family)),
      tickmode = "array", tickvals = stats$x_pos, ticktext = stats$interval_start,
      tickangle = -45, range = c(0.5, nrow(stats) + 0.5), fixedrange = FALSE,
      tickfont = list(size = theme$typography$axis_tick, family = theme$typography$family),
      showticklabels = TRUE
    ),
    yaxis = list(
      title = list(text = "Response Time (ms)", font = list(size = theme$typography$axis_label, family = theme$typography$family)),
      range = c(0, y_max_primary*1.02), separatethousands = TRUE, tickformat = ",.0f",
      tickfont = list(size = theme$typography$axis_tick, family = theme$typography$family),
      gridcolor = theme$palette$grid, zerolinecolor = theme$palette$grid
    ),
    barmode = "stack", bargap = 0.2, hovermode = "closest",
    hoverlabel = list(font = list(size = theme$typography$tooltip, family = theme$typography$family)),
    plot_bgcolor = theme$palette$background, paper_bgcolor = theme$palette$paper,
    margin = list(t = theme$spacing$margin_top, b = theme$spacing$margin_bottom,
                  l = theme$spacing$margin_left, r = theme$spacing$margin_right),
    annotations = list(
      x = 0.5, y = 1.05, xref = "paper", yref = "paper",
      text = sprintf("<b style='color:%s'>Performance Distribution – %s</b><br><span style='color:%s'>%s</span>",
                     theme$palette$text_primary, date_labels, theme$palette$text_secondary, group_filter),
      showarrow = FALSE, xanchor = "center", yanchor = "bottom",
      font = list(size = theme$typography$title, family = theme$typography$family)
    )
  )
  
  outliers_chart <- plot_ly() %>% add_grid_dividers(nrow(stats), y_min_overflow, y_max_overflow, theme)
  
  if (has_overflow) {
    for (i in 1:nrow(stats)) {
      if (!is.na(stats$q_lower[i]) && !is.na(stats$q_upper[i])) {
        row <- stats[i, ]
        box_x <- c(row$x_pos - 0.375, row$x_pos + 0.375, row$x_pos + 0.375, row$x_pos - 0.375, row$x_pos - 0.375)
        box_y <- c(row$q_lower, row$q_lower, row$q_upper, row$q_upper, row$q_lower)
        
        outliers_chart <- outliers_chart %>% add_trace(
          type = "scatter", mode = "lines",
          x = box_x, y = box_y,
          line = list(color = "rgba(0,0,0,0)", width = theme$dimensions$outline_stroke),
          showlegend = FALSE, hoverinfo = "skip"
        )
      }
    }
  }
  
  outliers_chart <- add_outliers(outliers_chart, outliers_overflow, theme)
  
  y_span <- y_max_overflow - y_min_overflow
  y_pad <- y_span * 0.05
  
  outliers_chart <- outliers_chart %>% layout(
    xaxis = list(tickmode = "array", tickvals = stats$x_pos, ticktext = rep("", nrow(stats)),
                 showticklabels = FALSE, range = c(0.5, nrow(stats) + 0.5), showgrid = FALSE),
    yaxis = list(
      range = c((y_min_overflow - y_pad)*0.99, (y_max_overflow + y_pad)*1.02),
      separatethousands = TRUE, tickformat = ",.0f",
      tickmode = if (has_overflow) "array" else "linear",
      tickvals = if (has_overflow) c(y_min_overflow, y_max_overflow) else c(),
      tickfont = list(size = theme$typography$axis_tick, family = theme$typography$family),
      showticklabels = has_overflow, showgrid = FALSE, zeroline = FALSE
    ),
    hovermode = "closest", plot_bgcolor = theme$palette$background,
    margin = list(l = theme$spacing$margin_left, r = theme$spacing$margin_right, t = 30, b = 0)
  )
  
  combined_chart <- subplot(outliers_chart, main_chart, nrows = 2,
                          heights = theme$spacing$subplot_height_ratio,
                          shareX = TRUE, titleY = TRUE, margin = 0.1) %>%
    layout(showlegend = FALSE, paper_bgcolor = theme$palette$paper,
           margin = list(t = theme$spacing$margin_top, b = theme$spacing$margin_bottom,
                         l = theme$spacing$margin_left, r = theme$spacing$margin_right))
  
  return(combined_chart)
}

# ============================================================================
# EXAMPLE USAGE
# ============================================================================

# Generate sample data
set.seed(42)
sample_data <- data.frame(
  timestamp = seq(
    from = as.POSIXct("2024-01-15 08:00:00", tz = "UTC"),
    length.out = 5000,
    by = 43.2
  ),
  group = sample(c("API_Gateway", "Auth_Service", "Database"), 5000, replace = TRUE),
  response = c(
    rlnorm(4750, meanlog = 5.5, sdlog = 0.8),
    rnorm(250, mean = 18000, sd = 5000)
  ),
  success = c(rep(TRUE, 4750), rep(FALSE, 250))
)

# Create visualization
chart <- create_performance_chart(data, "Type2")
print(chart)