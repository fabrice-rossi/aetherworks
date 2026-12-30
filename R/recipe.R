#' Recipes
#'
#' A recipe is a sequence of operations on a vessel. `recipe()` starts one,
#' with an empty vessel, and each of the other functions adds an operation,
#' so that a recipe is written with pipes, one operation per line. Writing a
#' recipe brews nothing: [canon_brew()] does.
#'
#' The amounts are rounded when the recipe is written: grams, atmospheres and
#' volts to 0.1; millilitres, degrees, minutes and days to 1. Ingredients
#' added one after the other are merged and sorted by id, so that two recipes
#' that do the same thing are identical.
#'
#' - `add()`: put some grams of an ingredient into the vessel, or of a bottled
#'   potion (its id after `@`, as in `"@sal_ferrum"`). The bottled potions are
#'   those of the Codex that keep, brewed by their reference recipes. The
#'   liquids of a liquid ingredient, or of a potion, join the layers of the
#'   same liquids.
#' - `grind()`: free a part of the bound essence, half of it at intensity 1,
#'   three quarters at 2 and nearly nine tenths at 3 (a share 1 - exp(-0.7 x
#'   intensity)). Grinding warms the vessel by 5 degrees per intensity.
#' - `dissolve()`: pour in some millilitres of `"water"`, `"oil"` or
#'   `"mercury"`. The liquids never mix. A liquid that the vessel already
#'   holds joins its layer, and another one makes a new layer. The free
#'   essence is then shared out between the layers (see [liquids()]).
#' - `heat()`: heat at a temperature (degrees Celsius) for some minutes. Heat
#'   changes each essence into the next one, makes consuming pairs unite,
#'   frees bound essence and, in an open vessel, evaporates what boils.
#' - `pressurize()`: seal the vessel at a pressure (atmospheres). `seal()` is
#'   `pressurize(1)`. Heat and free volatile essence then raise the pressure,
#'   and the vessel bursts above its rating, 4 atm.
#' - `distill()`: heat in an open still at a temperature (degrees Celsius)
#'   for some minutes (20 by default), and collect the vapours. The brew
#'   changes as in any heat, while what boils evaporates and condenses in the
#'   receiver. Keep the `"distillate"` (what the receiver holds, at room
#'   temperature) or the `"residue"` (what stayed in the boiler, still hot).
#'   The still works at 1 atm, or under a vacuum (`atm` down to 0.1), where
#'   everything boils at a lower temperature: water boils at about 33 degrees
#'   at 0.1 atm.
#' - `galvanize()`: run a current (volts) through the brew for some minutes.
#'   It changes each essence into the previous one, without heat, and flows
#'   through water and mercury only.
#' - `quench()`: cool the brew at once in a cold bath. A part of the free
#'   essence that never boils is bound again, and consuming pairs unite a
#'   hundred times more slowly until the next heat.
#' - `decant()`: separate the layer of a liquid, with its share of the free
#'   essence. Keep the `"layer"`, its `"filtrate"` (the layer passed through
#'   a filter) or the `"rest"` (all but the layer). The solids stay with the
#'   rest, and so does what a filter holds back: the filtrate holds only the
#'   essence dissolved in the liquid, that is its share in the layer times its
#'   affinity for the liquid.
#' - `rest()`: leave the open vessel for some days at a temperature (degrees
#'   Celsius, 0 to 40), by default 18, that of the cellar. The manufactories
#'   keep their bottles in a cold store at 4. The brew changes as when it is
#'   heated, but much more slowly, and more slowly still in the cold.
#' - `blend()`: brew another recipe, a *preparation*, in a vessel of its own,
#'   and pour it into this one. The masses add up, liquid by liquid for the
#'   layers. The temperature is the mean of the two, weighted by the grams of
#'   solids and essence plus the millilitres of liquid, and the vessel is open
#'   afterwards. The brew counts as quenched only if both were, and its
#'   coction is the shorter of the two. Blending does not start the coction
#'   again as adding does: two preparations that each had their coction may be
#'   blended cold. A vessel that holds nothing does not count in either rule.
#'   A preparation that exploded is lost.
#'
#' @param recipe A recipe.
#' @param ingredient An ingredient id, or `@` followed by a potion id.
#' @param grams,intensity,ml,celsius,minutes,atm,volts,days Amounts, in the
#'   units given above. `intensity` is 1, 2 or 3.
#' @param liquid One of `"water"`, `"oil"`, `"mercury"`.
#' @param keep For `distill()`, `"distillate"` or `"residue"`; for
#'   `decant()`, `"layer"`, `"filtrate"` or `"rest"`.
#' @param preparation A recipe, or its signature, brewed apart by `blend()`.
#'
#' @returns A recipe (class `aw_recipe`).
#' @seealso [canon_brew()] to brew a recipe, [recipe_signature()] to write it
#'   on one line.
#' @export
#' @examples
#' r <- recipe() |>
#'   add("bright_electrum_calx", 21.6) |>
#'   add("red_nitre", 2.4) |>
#'   grind(3) |>
#'   dissolve("water", 200) |>
#'   heat(80, 20)
#' r
#' canon_brew(r)
#'
#' # two preparations, each heated in its own vessel, then blended
#' nitre <- recipe() |>
#'   add("red_nitre", 10) |>
#'   grind(3) |>
#'   dissolve("water", 100) |>
#'   heat(90, 20)
#' recipe() |>
#'   add("glim_borax", 10) |>
#'   grind(3) |>
#'   dissolve("water", 100) |>
#'   heat(90, 20) |>
#'   blend(nitre) |>
#'   quench()
recipe <- function() {
  structure(list(steps = list()), class = "aw_recipe")
}

#' @rdname recipe
#' @export
add <- function(recipe, ingredient, grams) {
  check_recipe(recipe)
  if (!is.character(ingredient) || length(ingredient) != 1 ||
    !grepl("^@?[a-z][a-z0-9_]*$", ingredient)) {
    stop("`ingredient` must be an ingredient id (a-z, 0-9 and _), or `@` and a potion id.",
      call. = FALSE
    )
  }
  grams <- check_amount(grams, "grams", 1)
  steps <- recipe$steps
  run_start <- length(steps) + 1L
  while (run_start > 1L && steps[[run_start - 1L]]$op == "add") {
    run_start <- run_start - 1L
  }
  run <- steps[seq_len(length(steps) - run_start + 1L) + run_start - 1L]
  ids <- c(vapply(run, `[[`, "", "ingredient"), ingredient)
  amounts <- c(vapply(run, `[[`, 0, "grams"), grams)
  total <- tapply(amounts, ids, sum)
  total <- total[order(names(total), method = "radix")]
  merged <- lapply(names(total), function(id) {
    list(op = "add", ingredient = id, grams = round(total[[id]], 1))
  })
  recipe$steps <- c(steps[seq_len(run_start - 1L)], merged)
  recipe
}

#' @rdname recipe
#' @export
grind <- function(recipe, intensity = 1) {
  if (!intensity %in% 1:3) {
    stop("`intensity` must be 1, 2 or 3.", call. = FALSE)
  }
  add_step(recipe, list(op = "grind", intensity = as.integer(intensity)))
}

#' @rdname recipe
#' @export
dissolve <- function(recipe, liquid, ml) {
  liquid <- match.arg(liquid, names(liquid_constants()$density))
  add_step(recipe, list(op = "dissolve", liquid = liquid, ml = check_amount(ml, "ml", 0)))
}

#' @rdname recipe
#' @export
heat <- function(recipe, celsius, minutes) {
  add_step(recipe, list(
    op = "heat", celsius = check_temperature(celsius),
    minutes = check_amount(minutes, "minutes", 0)
  ))
}

#' @rdname recipe
#' @export
pressurize <- function(recipe, atm) {
  add_step(recipe, list(op = "pressurize", atm = check_amount(atm, "atm", 1)))
}

#' @rdname recipe
#' @export
seal <- function(recipe) {
  pressurize(recipe, 1)
}

#' @rdname recipe
#' @export
distill <- function(recipe, keep = c("distillate", "residue"), celsius, minutes = 20, atm = 1) {
  keep <- match.arg(keep)
  atm <- check_amount(atm, "atm", 1)
  if (atm > 1) {
    stop("A still works at 1 atm or under vacuum: `atm` must be at most 1.", call. = FALSE)
  }
  add_step(recipe, list(
    op = "distill", keep = keep, celsius = check_temperature(celsius),
    minutes = check_amount(minutes, "minutes", 0), atm = atm
  ))
}

#' @rdname recipe
#' @export
galvanize <- function(recipe, volts, minutes) {
  add_step(recipe, list(
    op = "galvanize", volts = check_amount(volts, "volts", 1),
    minutes = check_amount(minutes, "minutes", 0)
  ))
}

#' @rdname recipe
#' @export
blend <- function(recipe, preparation) {
  if (is.character(preparation)) {
    preparation <- parse_signature(preparation)
  }
  check_recipe(preparation)
  if (!length(preparation$steps)) {
    stop("`preparation` must have at least one step.", call. = FALSE)
  }
  add_step(recipe, list(op = "blend", preparation = preparation))
}

#' @rdname recipe
#' @export
quench <- function(recipe) {
  add_step(recipe, list(op = "quench"))
}

#' @rdname recipe
#' @export
decant <- function(recipe, liquid, keep = c("layer", "rest", "filtrate")) {
  liquid <- match.arg(liquid, names(liquid_constants()$density))
  keep <- match.arg(keep)
  add_step(recipe, list(op = "decant", liquid = liquid, keep = keep))
}

#' @rdname recipe
#' @export
rest <- function(recipe, days, celsius = 18) {
  add_step(recipe, list(
    op = "rest", days = check_amount(days, "days", 0), celsius = check_rest_temperature(celsius)
  ))
}

#' @export
print.aw_recipe <- function(x, ...) {
  cat("<aw_recipe>", if (length(x$steps)) recipe_signature(x) else "(empty)", "\n")
  invisible(x)
}

#' Signatures of recipes
#'
#' The signature of a recipe writes it on one line: one token per operation,
#' separated by `|`. A preparation, brewed apart and poured in by [blend()],
#' is written as its own signature between brackets, so that the `|` outside
#' the brackets separate the operations of the recipe. `recipe_signature()`
#' gives the signature of a recipe, and `parse_signature()` turns a signature
#' into the recipe, to go on with it.
#'
#' A recipe prints as its signature, and the functions that take a recipe also
#' take its signature.
#'
#' | Token | Operation |
#' | --- | --- |
#' | `<ingredient>:<grams>` | `add()` (`@<potion>:<grams>` for a bottled potion) |
#' | `G<intensity>` | `grind()` |
#' | `S:<liquid>:<ml>` | `dissolve()` |
#' | `H<celsius>:<minutes>` | `heat()` |
#' | `P<atm>` | `pressurize()` |
#' | `D:<dist or res>:<celsius>:<minutes>[:<atm>]` | `distill()` (`atm` only under vacuum) |
#' | `V<volts>:<minutes>` | `galvanize()` |
#' | `Q` | `quench()` |
#' | `L:<liquid>:<layer, rest or filtrate>` | `decant()` |
#' | `R<days>[:<celsius>]` | `rest()` (`celsius` unless 18) |
#' | `+[<signature>]` | `blend()` |
#'
#' @param recipe A recipe.
#' @param signature A signature.
#' @returns `recipe_signature()` returns a string; `parse_signature()`
#'   returns a recipe.
#' @export
#' @examples
#' r <- recipe() |> add("fume_lumen_bloom", 10) |> add("brassy_glow_ash", 8) |>
#'   dissolve("water", 50) |> heat(95, 10) |> quench()
#' s <- recipe_signature(r)
#' s
#' identical(parse_signature(s), r)
#' parse_signature("glim_borax:10|S:water:100|H90:20|+[red_nitre:10|S:water:100|H90:20]|Q")
recipe_signature <- function(recipe) {
  check_recipe(recipe)
  tokens <- vapply(recipe$steps, function(s) {
    switch(s$op,
      add = paste0(s$ingredient, ":", fmt_num(s$grams)),
      grind = paste0("G", s$intensity),
      dissolve = paste0("S:", s$liquid, ":", fmt_num(s$ml)),
      heat = paste0("H", fmt_num(s$celsius), ":", fmt_num(s$minutes)),
      pressurize = paste0("P", fmt_num(s$atm)),
      distill = paste0(
        "D:", if (s$keep == "distillate") "dist" else "res", ":", fmt_num(s$celsius), ":",
        fmt_num(s$minutes), if (s$atm != 1) paste0(":", fmt_num(s$atm))
      ),
      galvanize = paste0("V", fmt_num(s$volts), ":", fmt_num(s$minutes)),
      quench = "Q",
      decant = paste0("L:", s$liquid, ":", s$keep),
      rest = paste0("R", fmt_num(s$days), if (rest_celsius(s) != 18) paste0(":", fmt_num(rest_celsius(s)))),
      blend = paste0("+[", recipe_signature(s$preparation), "]")
    )
  }, character(1))
  paste(tokens, collapse = "|")
}

#' @rdname recipe_signature
#' @export
parse_signature <- function(signature) {
  if (!is.character(signature) || length(signature) != 1 || is.na(signature)) {
    stop("`signature` must be a single string.", call. = FALSE)
  }
  num <- "([0-9]+(?:\\.[0-9]+)?)"
  r <- recipe()
  if (!nzchar(signature)) {
    return(r)
  }
  for (token in split_signature(signature)) {
    m <- function(pattern) {
      regmatches(token, regexec(paste0("^", pattern, "$"), token, perl = TRUE))[[1]]
    }
    if (length(x <- m(paste0("(@?[a-z][a-z0-9_]*):", num)))) {
      r <- add(r, x[2], as.numeric(x[3]))
    } else if (length(x <- m("G([123])"))) {
      r <- grind(r, as.integer(x[2]))
    } else if (length(x <- m(paste0("S:(water|oil|mercury):", num)))) {
      r <- dissolve(r, x[2], as.numeric(x[3]))
    } else if (length(x <- m(paste0("H", num, ":", num)))) {
      r <- heat(r, as.numeric(x[2]), as.numeric(x[3]))
    } else if (length(x <- m(paste0("P", num)))) {
      r <- pressurize(r, as.numeric(x[2]))
    } else if (length(x <- m(paste0("D:(dist|res):", num, ":", num, "(?::", num, ")?")))) {
      r <- distill(
        r, if (x[2] == "dist") "distillate" else "residue", as.numeric(x[3]), as.numeric(x[4]),
        if (nzchar(x[5])) as.numeric(x[5]) else 1
      )
    } else if (length(x <- m(paste0("V", num, ":", num)))) {
      r <- galvanize(r, as.numeric(x[2]), as.numeric(x[3]))
    } else if (token == "Q") {
      r <- quench(r)
    } else if (length(x <- m("L:(water|oil|mercury):(layer|rest|filtrate)"))) {
      r <- decant(r, x[2], x[3])
    } else if (length(x <- m(paste0("R", num, "(?::", num, ")?")))) {
      r <- rest(r, as.numeric(x[2]), if (nzchar(x[3])) as.numeric(x[3]) else 18)
    } else if (length(x <- m("\\+\\[(.*)\\]"))) {
      r <- blend(r, parse_signature(x[2]))
    } else {
      stop(sprintf("Cannot read the token `%s` of the signature.", token), call. = FALSE)
    }
  }
  r
}

#' Split a signature into its tokens
#'
#' Splits on the `|` outside brackets, so that the signature of a
#' preparation stays in one token.
#' @param signature A non-empty signature.
#' @returns A character vector of tokens; an error when brackets do not match.
#' @noRd
split_signature <- function(signature) {
  chars <- strsplit(signature, "", fixed = TRUE)[[1]]
  depth <- cumsum((chars == "[") - (chars == "]"))
  if (any(depth < 0) || depth[length(depth)] != 0) {
    stop("The brackets of the signature do not match.", call. = FALSE)
  }
  cut <- which(chars == "|" & depth == 0)
  starts <- c(1L, cut + 1L)
  ends <- c(cut - 1L, length(chars))
  substring(signature, starts, ends)
}

#' The token of each step of a recipe in its signature
#' @param recipe A recipe.
#' @returns A character vector, one token per step.
#' @noRd
step_tokens <- function(recipe) {
  vapply(recipe$steps, function(s) {
    recipe_signature(structure(list(steps = list(s)), class = "aw_recipe"))
  }, "")
}

#' Append a step to a recipe
#' @param recipe A recipe.
#' @param step A list with `op` and its arguments.
#' @returns The recipe.
#' @noRd
add_step <- function(recipe, step) {
  check_recipe(recipe)
  recipe$steps <- c(recipe$steps, list(step))
  recipe
}

#' @noRd
check_recipe <- function(recipe) {
  if (!inherits(recipe, "aw_recipe")) {
    stop("`recipe` must be a recipe (see recipe()).", call. = FALSE)
  }
  invisible(recipe)
}

#' Check and round a positive amount
#' @param x The amount.
#' @param what Its name, for messages.
#' @param digits Rounding digits.
#' @returns The rounded amount; an error unless it is positive.
#' @noRd
check_amount <- function(x, what, digits) {
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x)) {
    stop(sprintf("`%s` must be a single number.", what), call. = FALSE)
  }
  x <- round(x, digits)
  if (x <= 0) {
    stop(sprintf("`%s` must be positive (after rounding to %d digits).", what, digits),
      call. = FALSE
    )
  }
  x
}

#' Check and round a temperature (degrees Celsius, 0 to 400)
#' @noRd
check_temperature <- function(x) {
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < 0 || x > 400) {
    stop("A temperature must be a single number of degrees Celsius, from 0 to 400.",
      call. = FALSE
    )
  }
  round(x)
}

#' Check and round the temperature of a rest (degrees Celsius, 0 to 40)
#' @noRd
check_rest_temperature <- function(x) {
  if (!is.numeric(x) || length(x) != 1 || !is.finite(x) || x < 0 || x > 40) {
    stop("A brew rests at a temperature from 0 to 40 degrees Celsius.", call. = FALSE)
  }
  round(x)
}

#' The temperature of a rest step: 18 degrees when the step has none
#' @param step A rest step.
#' @returns Degrees Celsius.
#' @noRd
rest_celsius <- function(step) {
  if (is.null(step$celsius)) 18 else step$celsius
}

#' Format a rounded number without exponent or trailing zeros
#' @noRd
fmt_num <- function(x) {
  format(x, scientific = FALSE, trim = TRUE, digits = 15)
}
