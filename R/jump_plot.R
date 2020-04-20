#' Visualizing Jumps Compared to Simple Splines
#'
#' @param df Input dataframe.
#' @param y Column name of y column.
#' @param index Column name of index column.
#' @param log Whether to use logged values of y.
#' Defaults to true
#'
#' @importFrom scales date_format
#' @importFrom stats StructTS
#' @importFrom gss ssanova
#' @importFrom tibble tibble
#' @importFrom ggplot2 ggplot
#' @importFrom ggplot2 geom_point
#' @importFrom ggplot2 xlab
#' @importFrom ggplot2 ylab
#' @importFrom ggplot2 geom_line
#' @importFrom ggplot2 ggtitle
#' @importFrom ggplot2 theme
#' @importFrom ggplot2 scale_x_datetime
#' @importFrom ggplot2 element_text
#' @importFrom ggplot2 aes
#' @importFrom ggplot2 margin
#'
#' @export

jump_plot <- function(df,
                      y,
                      index,
                      ylab,
                      choices = c("mp", "ss", "arima"),
                      known = FALSE,
                      log = TRUE,
                      facet = TRUE,
                      nbasis = 200,
                      method = "m",
                      k = 6,
                      alpha = 0.05,
                      date_fm = "%b\n'%y",
                      date_br = "6 months",
                      ...) {

  mp <- ss <- NULL

  if (!is.character(y) | !is.character(index)) {
    stop("Input column names for y and index.")
  }
  if (length(choices) == 0) {
    stop("Specify a choice of algorithm(s).")
  }
  if (length(intersect(names(df), c("y", "arima", "mp", "ss", "type"))) > 0) {
    message("This function may overwrite some columns. Please check.")
  }

  df[[index]] <- as.numeric(as.Date(df[[index]], tz = "EST"))

  if (log) {
    df[[paste0(y, ".orig")]] <- df[[y]]
    df[[y]] <- log(df[[y]] + 1)
  }

  ## Running averages skipped, just the local level model
  if ("arima" %in% choices) {
    df <- df %>%
      ungroup() %>%
      left_join(
        ., {.} %>%
          group_by(!!as.name(index)) %>%
          summarise(
            !!as.name(paste0(y, "_mean")) := mean(!!as.name(y))
          ) %>%
          bind_cols(
            ., tibble(
              arima = StructTS(.[[paste0(y, "_mean")]])$fit[, 1]
            )
          )
      )
  }

  yvec <- df[[y]]
  idx <- df[[index]]

  ## Smoothing Splines
  if ("ss" %in% choices) {
    ss <- ssanova(yvec ~ idx, method = method, nbasis = nbasis, ...)
    df[["ss"]] <- fitted(ss)
  }

  ## Ratkovic Eng 2009 Algorithm
  if ("mp" %in% choices) {
    mp <- mix_pen(idx, yvec, k = k, nbasis = nbasis, ...)
    df[["mp"]] <- mp$y
  }

  ## Recover to Date
  df[[index]] <- as.Date(df[[index]], origin = "1970-01-01", tz = "EST")

  if (facet) {
    p <- intersect(c("ss", "mp", "arima"), choices) %>%
      set_names(., .) %>%
      map(
        ~ df %>%
          select(!!as.name(y), !!as.name(index), y := .x) %>%
          mutate(type = .x)
      ) %>%
      bind_rows() %>%
      mutate(
        type = factor(
          type, levels = c("mp", "ss", "arima"),
          labels = c(
            "Ratkovic and Eng 2009", "Smoothing Splines", "Local Level Model"
          )
        )
      ) %>%
      ggplot(aes(x = as.POSIXct(!!as.name(index)))) +
      facet_wrap( ~ type, ncol = 2) +
      geom_line(aes(y = y)) +
      geom_point(aes(y = !!as.name(y)), alpha = alpha) +
      scale_x_datetime(breaks = date_br, labels = date_format(date_fm)) +
      xlab("Date") +
      ylab(ylab)

  } else {
    p <- ggplot(data = df, aes(x = as.POSIXct(!!as.name(index)))) +
      geom_point(aes(y = yvec), alpha = alpha)

    if ("ss" %in% choices) {
      p <- p + geom_line(aes(y = ss, colour = "#e41a1c"))
    }
    if ("mp" %in% choices) {
      p <- p + geom_line(aes(y = mp, colour = "#377eb8"))
    }
    if ("arima" %in% choices) {
      p <- p + geom_line(aes(y = arima, colour = "black"))
    }

    if (length(choices) > 1) {
      p <- p +
        scale_color_manual(
          labels = c(
            "Smoothing Splines", "Ratkovic Eng 2009", "Local Level Model"
          ),
          values = c("#e41a1c", "#377eb8", "black")
        )
    }

    p <- p +
      scale_x_datetime(breaks = date_br, labels = date_format(date_fm)) +
      xlab("Date") +
      ylab(ylab)
  }

  list(p = p, mp = mp, ss = ss, arima = df)
}
