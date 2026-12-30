test_that("a brew path ends where the brew ends", {
  w <- workshop_world()
  sig <- w$potions$reference[w$potions$id == "galvanic_ichor"]
  p <- brew_path(w, sig)
  out <- brew(w, sig)
  expect_identical(p$outcome[names(p$outcome) != "trace"], out[names(out) != "trace"])
  last <- p$path[nrow(p$path), ]
  expect_equal(unlist(last[w$essences], use.names = FALSE), out$vessel$free)
  expect_equal(last$volume, sum(vessel_volumes(out$vessel)))
  expect_equal(last$temp, out$vessel$temp)
  steps <- parse_signature(sig)$steps
  expect_identical(p$steps$op, vapply(steps, `[[`, "", "op"))
  expect_identical(max(p$steps$end), sum(vapply(steps, step_minutes, numeric(1))))
  expect_true(all(diff(p$path$minutes) >= 0))
  expect_true(all(diff(p$path$step) >= 0))
  i <- which(p$steps$op == "blend")
  expect_s3_class(p$preparations[[as.character(i)]], "aw_path")
  expect_output(print(p), "outcome: galvanic_ichor")
})

test_that("a rest lasts days and an explosion stops the path", {
  w <- workshop_world()
  p <- brew_path(w, "rivet_ore:15.6|saltstone:8.4|G3|S:water:200|H80:20|R2")
  expect_identical(max(p$path$minutes), 20 + 2 * 1440)
  boom <- brew_path(w, "steam_spring:30|G3|S:water:200|P2|H100:20|Q")
  expect_identical(boom$outcome$potion, "explosion")
  expect_false(any(boom$path$step == 6))
  expect_output(print(boom), "outcome: explosion$")
})

test_that("the last record of a brew stays on the axis of its plot", {
  canon <- canonical_world()
  recipes <- c(
    canon$potions$reference,
    "ember_mica:19.2|pale_alum:4.8|G3|S:water:200|H80:20"
  )
  for (r in recipes) {
    map <- path_axis(brew_path(canon, r))
    expect_lte(max(map$x), max(map$bands$to))
  }
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")
  grDevices::pdf(NULL)
  on.exit(grDevices::dev.off())
  expect_no_warning(print(plot_brew(canon, recipes[length(recipes)])))
})

test_that("brews are drawn", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("patchwork")
  w <- workshop_world()
  draw <- function(plot) {
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off())
    print(plot)
    invisible(TRUE)
  }
  p <- brew_path(w, w$potions$reference[w$potions$id == "rustbane"])
  expect_true(draw(plot_brew(w, p)))
  expect_true(draw(plot_brew(w, p$preparations[[1]], potion = "rustbane", title = "A preparation")))
  expect_true(draw(plot_brew(w, "mist_dust:10|S:water:100|H60:10|R3", potion = NA)))
  expect_true(draw(plot_brew(w, "steam_spring:30|G3|S:water:200|P2|H100:20|Q")))
  expect_true(draw(plot_brew(w, "rivet_ore:10|D:res:60:20:0.5")))
  expect_error(plot_brew(w, p, potion = "elixir"), "No potion `elixir`")
  styled <- plot_brew(w, p,
    theme = ggplot2::theme_minimal(base_size = 11, base_family = "serif"),
    colours = c(key = "darkgreen", heat = "#f0e0c0")
  )
  expect_true(draw(styled))
  expect_identical(styled[[1]]$layers[[3]]$aes_params$family, "serif")
  expect_true(draw(plot_brew(w, p, theme = ggplot2::theme(text = ggplot2::element_text(colour = "grey20")))))
  expect_error(plot_brew(w, p, colours = c(blue = "blue")), "Unknown colours: `blue`")
  expect_error(plot_brew(w, p, colours = "blue"), "Unknown colours")
  other <- w
  other$id <- "other"
  expect_error(plot_brew(other, p), "brewed in world `workshop`")
})
