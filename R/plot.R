#' Draw the path of a brew
#'
#' Draws a brew through time (see [brew_path()]). The steps are on top, then
#' comes one panel per essence, with the grams of its free essence (the key
#' essences of the potion are in colour), then the residue, the liquids and
#' the temperature of the vessel.
#'
#' A step that lasts is a shaded band, as wide as its minutes; a rest is drawn
#' as wide as all the other timed steps together, and labelled in days. The
#' colour of a band tells the operation: by default orange for a heat, blue
#' for a current, purple for a distillation and grey for a rest. The steps
#' that take no time and follow one another share a narrow band with a letter:
#' what they change is drawn there, and the text under the title says what
#' they are.
#'
#' Needs the ggplot2 and patchwork packages.
#'
#' @param world The world of the brew.
#' @param x A brew path, or a recipe or its signature (then brewed with
#'   [brew_path()]).
#' @param potion The potion whose key essences are in colour: by default the
#'   outcome's potion, none for a sludge; `NA` for none.
#' @param title A title; by default the potion and the outcome.
#' @param theme A ggplot2 theme to draw on, complete or not: by default
#'   `ggplot2::theme_minimal(base_size = 9)`, to which an incomplete theme
#'   is added. The labels of the actions take its font and size.
#' @param colours Named colours replacing some of the defaults: `key`, the
#'   key essences (default blue); `other`, a muted colour for the other
#'   essences and the instantaneous steps (grey); `ink`, a dark colour for
#'   the vessel and the labels (near black); and the shading of the timed
#'   steps,
#'   `heat`, `galvanize`, `distill` and `rest`.
#' @returns A patchwork (a ggplot2 object), printed to draw it.
#' @seealso [brew_path()].
#' @keywords internal
#' @export
#' @examples
#' w <- canonical_world()
#' if (requireNamespace("ggplot2", quietly = TRUE) &&
#'   requireNamespace("patchwork", quietly = TRUE)) {
#'   # Ferrum and Quintessence are a consuming pair: they are cooked in two
#'   # preparations, blended, then quenched
#'   p <- brew_path(w, w$potions$reference[w$potions$id == "ferrum_quintessence"])
#'   plot_brew(w, p)
#'   # the preparation that is poured in, brewed in a vessel of its own
#'   plot_brew(w, p$preparations[[1]], potion = "ferrum_quintessence")
#'   # in the style of a document: its font and its colours
#'   plot_brew(w, p,
#'     theme = ggplot2::theme_minimal(base_size = 10, base_family = "serif"),
#'     colours = c(key = "#2C625D", heat = "#EDD9B4")
#'   )
#' }
plot_brew <- function(world, x, potion = NULL, title = NULL, theme = NULL, colours = NULL) {
  rlang::check_installed(c("ggplot2", "patchwork"), reason = "to draw a brew.")
  col <- c(
    key = "#257de0", other = "#8f8f8f", ink = "#333333",
    heat = "#fbe3d4", galvanize = "#dce8f8", distill = "#ebe0f5", rest = "#ececec"
  )
  if (!is.null(colours)) {
    unknown <- setdiff(names(colours), names(col))
    if (is.null(names(colours)) || any(names(colours) == "") || length(unknown)) {
      stop(sprintf(
        "Unknown colours: %s; name them among %s.",
        paste0("`", if (length(unknown)) unknown else "(unnamed)", "`", collapse = ", "),
        paste0("`", names(col), "`", collapse = ", ")
      ), call. = FALSE)
    }
    col[names(colours)] <- colours
  }
  base <- ggplot2::theme_minimal(base_size = 9)
  if (!is.null(theme)) {
    base <- base + theme
  }
  base_size <- base$text$size
  family <- if (is.null(base$text$family)) "" else base$text$family
  if (!inherits(x, "aw_path")) {
    x <- brew_path(world, x)
  }
  if (!identical(x$world, world$id)) {
    stop(sprintf("The path was brewed in world `%s`, not `%s`.", x$world, world$id), call. = FALSE)
  }
  ess <- world$essences
  pot <- world$potions
  comp <- as.matrix(x$path[ess])
  if (is.null(potion)) {
    potion <- if (x$outcome$potion %in% pot$id) x$outcome$potion else NA
  }
  i_pot <- match(potion, pot$id)
  if (!is.na(potion) && is.na(i_pot)) {
    stop(sprintf("No potion `%s` in world `%s`.", potion, world$id), call. = FALSE)
  }
  keys <- if (is.na(i_pot)) character() else pot$keys[[i_pot]]

  map <- path_axis(x)
  t <- map$x
  name <- function(id) tools::toTitleCase(gsub("_", " ", id))
  shade <- col[c("heat", "galvanize", "distill", "rest")]
  bands <- map$bands
  timed <- bands[bands$kind == "timed", ]
  timed$fill <- shade[timed$op]
  background <- list(
    ggplot2::geom_rect(
      data = timed,
      ggplot2::aes(xmin = .data$from, xmax = .data$to, ymin = -Inf, ymax = Inf, fill = .data$fill),
      inherit.aes = FALSE
    ),
    ggplot2::scale_fill_identity(),
    ggplot2::geom_vline(
      data = bands[bands$kind == "instant", ], ggplot2::aes(xintercept = (.data$from + .data$to) / 2),
      colour = col[["other"]], alpha = 0.5, linewidth = 0.3, linetype = "dotted"
    )
  )
  xs <- ggplot2::scale_x_continuous(
    limits = range(c(0, bands$to)), breaks = map$breaks$x, labels = map$breaks$label,
    expand = ggplot2::expansion(mult = 0.01)
  )
  theme <- base + ggplot2::theme(
    panel.grid.minor = ggplot2::element_blank(), panel.grid.major.x = ggplot2::element_blank(),
    panel.grid.major.y = ggplot2::element_line(linewidth = 0.3),
    axis.title.y = ggplot2::element_text(size = ggplot2::rel(0.9)),
    strip.placement = "outside",
    strip.text.y.left = ggplot2::element_text(angle = 0, hjust = 1, size = ggplot2::rel(0.9))
  )
  no_x <- ggplot2::theme(axis.text.x = ggplot2::element_blank())
  panel <- function(data, y, label, ...) {
    ggplot2::ggplot(data, ggplot2::aes(.data$t, .data[[y]])) + background + xs + theme +
      ggplot2::expand_limits(y = 0) + ggplot2::labs(x = NULL, y = label) + list(...)
  }

  labs_df <- bands
  labs_df$y <- ifelse(labs_df$kind == "instant", 0.9, 0.1)
  labs_df$hjust <- 0.5
  labs_df$at <- (labs_df$from + labs_df$to) / 2
  first <- labs_df$kind == "instant" & labs_df$from <= 0
  labs_df$at[first] <- 0
  labs_df$hjust[first] <- 0
  actions <- ggplot2::ggplot(labs_df) + background + xs + theme + no_x +
    ggplot2::geom_text(
      ggplot2::aes(.data$at, .data$y, label = .data$label),
      hjust = labs_df$hjust, vjust = ifelse(labs_df$kind == "instant", 1, 0),
      fontface = ifelse(labs_df$kind == "instant", "bold", "plain"), family = family,
      size = base_size / ggplot2::.pt * ifelse(labs_df$kind == "instant", 0.95, 0.73),
      lineheight = 0.9, colour = col[["ink"]]
    ) +
    ggplot2::scale_y_continuous(limits = c(0, 1), breaks = NULL) +
    ggplot2::labs(x = NULL, y = "actions")

  long <- data.frame(
    t = rep(t, length(ess)), essence = factor(rep(name(ess), each = length(t)), levels = name(ess)),
    grams = as.vector(comp), role = rep(ifelse(ess %in% keys, "key", "other"), each = length(t))
  )
  essences <- panel(long, "grams", "free essence, g", no_x) +
    ggplot2::geom_line(ggplot2::aes(group = .data$essence, colour = .data$role), linewidth = 0.6) +
    ggplot2::scale_colour_manual(
      values = col[c("key", "other")], guide = "none"
    ) +
    ggplot2::facet_grid(essence ~ ., switch = "y")

  one <- data.frame(t = t, residue = x$path$residue, volume = x$path$volume, temp = x$path$temp)
  vessel <- list(
    panel(one, "residue", "residue,\ng", no_x, ggplot2::geom_line(linewidth = 0.6, colour = col[["ink"]])),
    panel(one, "volume", "liquids,\nml", no_x, ggplot2::geom_line(linewidth = 0.6, colour = col[["ink"]])),
    panel(one, "temp", "temperature,\n\u00b0C", ggplot2::geom_line(linewidth = 0.6, colour = col[["ink"]])) +
      ggplot2::labs(x = map$title)
  )
  heights <- c(0.7, 0.75 * length(ess))
  plots <- list(actions, essences)
  plots <- c(plots, vessel)
  heights <- c(heights, 0.6, 0.6, 0.8)

  out <- x$outcome
  subtitle <- sprintf(
    "Outcome: %s%s%s", name(out$potion), if (is.na(out$grade)) "" else paste0(" (", out$grade, ")"),
    if (length(out$events)) paste0("; events: ", paste(out$events, collapse = ", ")) else ""
  )
  if (!is.na(i_pot)) {
    subtitle <- paste0(subtitle, "\nKey essences of ", name(potion), ", in colour: ", paste(name(keys), collapse = ", "))
  }
  if (nrow(map$legend)) {
    subtitle <- paste0(subtitle, "\n", paste(map$legend$text, collapse = "\n"))
  }
  if (length(x$preparations)) {
    subtitle <- paste0(
      subtitle, "\nPreparations poured in at step ", paste(names(x$preparations), collapse = ", "),
      ": see the path's `preparations`."
    )
  }
  if (is.null(title)) {
    title <- if (is.na(i_pot)) "A brew" else sprintf("A brew of %s", name(potion))
  }
  patchwork::wrap_plots(plots, ncol = 1, heights = heights) +
    patchwork::plot_annotation(
      title = title, subtitle = subtitle,
      caption = "Shaded bands: timed steps, named above. Dotted lines: instantaneous steps, lettered above.",
      theme = base + ggplot2::theme(
        plot.title = ggplot2::element_text(face = "bold", size = ggplot2::rel(1.2)),
        plot.subtitle = ggplot2::element_text(size = ggplot2::rel(0.9)),
        plot.caption = ggplot2::element_text(size = ggplot2::rel(0.8), colour = col[["ink"]])
      )
    )
}

#' The time axis of a brew plot
#'
#' Maps the minutes of a brew path to a drawing axis: a timed step is as
#' long as its minutes, a rest as long as the timed steps of the brew (or
#' its own minutes when the brew has none), and each run of instantaneous
#' steps gets a band 6% as long as the brew, where the changes made by its
#' steps are drawn one after the other.
#' @param x A brew path.
#' @returns A list: `x`, the drawing position of each record of the path;
#'   `bands` (a data frame: `from`, `to`, `kind`, `op`, `label`); `breaks`
#'   (`x` and `label`, in real minutes, or days after a rest); `legend`, the
#'   text of each lettered run; `title`, the title of the axis.
#' @noRd
path_axis <- function(x) {
  st <- x$steps
  dur <- st$end - st$start
  brewing <- sum(dur[st$op != "rest"])
  span <- if (brewing > 0) brewing else max(sum(dur), 1)
  width <- ifelse(st$op == "rest", span, dur)
  gap <- 0.06 * (span + sum(width[st$op == "rest"]))
  instant <- dur == 0
  run <- cumsum(c(TRUE, diff(instant) != 0 | !instant[-1]))
  from <- to <- numeric(nrow(st))
  pos <- numeric(nrow(st))
  at <- 0
  bands <- list()
  letter <- 0
  legend <- character()
  for (r in unique(run)) {
    i <- which(run == r)
    if (instant[i[1]]) {
      pos[i] <- at + (seq_along(i) - 0.5) * gap / length(i)
      from[i] <- at
      to[i] <- at + gap
      letter <- letter + 1
      bands[[length(bands) + 1]] <- data.frame(
        from = at, to = at + gap, kind = "instant", op = st$op[i[1]], label = LETTERS[letter]
      )
      legend <- c(legend, paste0(LETTERS[letter], ": ", paste(vapply(i, function(j) step_text(st, j), ""), collapse = ", ")))
      at <- at + gap
    } else {
      from[i] <- at
      to[i] <- at + width[i]
      bands[[length(bands) + 1]] <- data.frame(
        from = at, to = at + width[i], kind = "timed", op = st$op[i], label = step_text(st, i, "\n")
      )
      at <- at + width[i]
    }
  }
  p <- x$path
  j <- p$step
  real <- p$minutes - st$start[j]
  xpos <- ifelse(dur[j] == 0, pos[j], from[j] + ifelse(dur[j] > 0, real / pmax(dur[j], 1e-12), 0) * (to[j] - from[j]))
  xpos[j == 0] <- 0
  xpos <- pmin(xpos, max(to))
  rested <- any(st$op == "rest")
  fmt <- function(m) {
    ifelse(rested & m >= 1440, paste0(format(round(m / 1440, 1), trim = TRUE), " d"), format(round(m, 1), trim = TRUE))
  }
  edges <- data.frame(x = c(0, to[!instant]), real = c(0, st$end[!instant]))
  edges <- edges[!duplicated(round(edges$x, 9)), ]
  list(
    x = xpos, bands = do.call(rbind, bands),
    breaks = data.frame(x = edges$x, label = fmt(edges$real)),
    legend = data.frame(text = legend),
    title = if (rested) "time, minutes (days after a rest); lettered bands take no time" else
      "time, minutes; lettered bands take no time"
  )
}

#' Readable text of a step of a brew path
#' @param steps The steps of a brew path.
#' @param i A step index.
#' @param sep Separator between the action and its duration.
#' @returns A string.
#' @noRd
step_text <- function(steps, i, sep = " ") {
  s <- parse_signature(steps$token[i])$steps[[1]]
  name <- function(id) gsub("_", " ", sub("^@", "bottled ", id))
  switch(s$op,
    add = sprintf("add %s %s g", name(s$ingredient), format(s$grams)),
    grind = sprintf("grind %d", s$intensity),
    dissolve = sprintf("%s %s ml", s$liquid, format(s$ml)),
    heat = sprintf("heat %s \u00b0C,%s%s min", format(s$celsius), sep, format(s$minutes)),
    pressurize = if (s$atm == 1) "seal" else sprintf("seal at %s atm", format(s$atm)),
    distill = sprintf(
      "distil %s \u00b0C%s,%s%s min, keep %s", format(s$celsius),
      if (s$atm == 1) "" else sprintf(" at %s atm", format(s$atm)), sep, format(s$minutes), s$keep
    ),
    galvanize = sprintf("current %s V,%s%s min", format(s$volts), sep, format(s$minutes)),
    blend = sprintf("pour in the preparation (step %d)", steps$step[i]),
    quench = "quench",
    decant = sprintf("decant %s, keep %s", s$liquid, s$keep),
    rest = sprintf("rest %s days%s", format(s$days), if (s$celsius == 18) "" else sprintf(" at %s \u00b0C", format(s$celsius)))
  )
}
