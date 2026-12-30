#' Integrate the kinetics of a vessel
#'
#' One ODE system on the free and bound essence masses, the residue, the
#' evaporated essence, the liquids and the temperature: generation (heat
#' turns the wheel forward), galvanic current (turns it backward, through
#' the conducting layers only), both across the gate between two
#' neighbours, which catalysts open; conjunction (the two neighbours of
#' essence j, j - 1 and j + 1, unite into j, a share `rho` of the joined
#' mass going to residue); decomposition (above its decomposition point an
#' essence breaks down into residue); release of bound essence; and, in an
#' open vessel, evaporation of essences and liquids near their boiling
#' points. Every term moves mass between compartments, so the total is
#' conserved; fixed-step RK4 preserves that linear invariant to rounding.
#'
#' The free essence is shared out between the liquid layers (see
#' `layer_shares()`): with shares p_jk and affinities s_jk, essence j is
#' dissolved for a share s_j = sum_k p_jk s_jk, and reacts with the mass
#' m_j (s_j + 0.1 (1 - s_j)) (undissolved essence at a tenth of the rate);
#' two essences unite layer by layer, at a rate summing p_{j-1,k}
#' p_{j+1,k} / V_k over the layers (a layer of less than 10 ml counting as
#' 10 ml); current acts on the share of an essence in the conducting
#' layers. Essences need a liquid to meet in. In a dry vessel, generation,
#' decomposition and conjunction run `dry_slow` times as fast as in one
#' layer of 10 ml in which every affinity is 0.1 (the reacting share shrinks
#' by `dry_slow` and the factor of the union grows by 1 / `dry_slow`), while
#' bound essence is released and essences evaporate as fast as in a liquid;
#' no current flows. A vessel is dry when it holds no liquid, or when its
#' liquids have boiled away: less than 1 ml in all, the volume below which
#' `dry_out()` removes a layer. Dry bodies then keep for months.
#'
#' The bath pulls the temperature towards its set point at rate `k_bath`;
#' each conjunction into essence j releases `heat_j` degrees per gram formed
#' per 100 ml of brew, or absorbs it when `heat_j` is negative (heat
#' capacity: liquid volume plus content, at least 10). A brew that heats itself
#' faster than the bath cools it runs away: the event `runaway` is recorded
#' when the temperature rises 20 degrees above the set point. A runaway stops
#' at the lowest boiling point of the liquids of an open vessel (the heat
#' boils the liquid instead) and at 400 degrees otherwise. After the
#' integration, a layer of less than 1 ml is gone.
#'
#' The integration itself runs in compiled code (`rk4_vessel()`,
#' src/kinetics.cpp), which follows this description term by term.
#'
#' The step comes from a bound lambda on the rates, taken from the current
#' masses and 15 degrees above the current temperature (or the set point, if
#' higher): h = remaining minutes / ceiling(remaining minutes x lambda /
#' 0.5), so that lambda x h <= 0.5, well inside RK4's stability limit (2.8);
#' scores then differ from those of a step ten times smaller by about 1e-5.
#' The bound and the step are recomputed every 25 steps, as soon as the
#' brew heats itself past that temperature, so that the step grows when a
#' reaction has run its course, and as soon as the rates outgrow the bound
#' (lambda x h above 0.75), as they do when a brew boils down and its
#' essences concentrate. The pull of the bath is linear and only
#' bounds the step by k_bath x h <= 1, where RK4 follows it to within 1%:
#' this matters at rest, when every other rate is small.
#'
#' @param vessel A vessel.
#' @param world A world.
#' @param minutes Duration.
#' @param generation Whether heat turns the wheel (off while galvanizing).
#' @param volts Galvanic voltage (0 when not galvanizing).
#' @param slow Rate multiplier (0.01 while resting).
#' @param still Whether the vessel is a still (distillation): open
#'   evaporation runs at `k_still` instead of `k_evap`.
#' @param record `NULL`, or a function called at the start and after every
#'   step with the minutes elapsed and the state, to draw a brew (see
#'   [brew_path()]). The state is a list: `free`, `bound`, `residue`,
#'   `volume`, the total volume of the liquids in ml, and `temp`.
#' @returns The vessel after integration, at its final temperature.
#' @noRd
integrate_vessel <- function(vessel, world, minutes, generation = TRUE,
                             volts = 0, slow = 1, still = FALSE, record = NULL) {
  if (minutes <= 0) {
    return(vessel)
  }
  k <- world$constants
  gl <- world$globals
  liq <- lapply(liquid_constants(), unname)
  n <- length(world$essences)
  set_temp <- vessel$temp
  open <- !vessel$sealed
  open_atm <- if (open) vessel$set_pressure else 1
  density <- liq$density
  liquids0 <- unname(vessel$liquids)
  present <- liquids0 > 0
  liquid_bp <- boiling_point(liq$boils, open_atm)
  ceiling_temp <- if (open && any(present)) {
    max(min(liquid_bp[present]), set_temp)
  } else {
    max(400, set_temp)
  }
  volume0 <- sum(liquids0 / density)
  capacity <- max(volume0 + vessel_content(vessel), 10)
  cat_conc <- 100 * vessel$catalyst / max(volume0, 10)
  gate <- k$gate + (1 - k$gate) * cat_conc / (cat_conc + gl$k_cat)
  boils <- boiling_point(k$boils, open_atm)
  par <- list(
    n = n,
    prev = wheel_index(seq_len(n) - 1L, n) - 1L,
    nxt = wheel_index(seq_len(n) + 1L, n) - 1L,
    set_temp = set_temp,
    ceiling_temp = ceiling_temp,
    open = open,
    open_atm = open_atm,
    alpha = gl$alpha,
    pressure_per_kelvin = if (vessel$sealed) {
      vessel$set_pressure / 291.15 * (1 + 0.05 * sum(vessel$free[boils < 200]))
    } else {
      NA_real_
    },
    generation = generation,
    g0 = rep_len(slow * k$g0, n),
    e_gen = rep_len(k$e_gen, n),
    h0 = rep_len(slow * k$h0 * if (isTRUE(vessel$quenched)) gl$quench_slow else 1, n),
    e_cons = rep_len(k$e_cons, n),
    kb0 = slow * gl$kb0,
    e_bind = gl$e_bind,
    k_dec = slow * gl$k_dec,
    decomposes = rep_len(k$decomposes, n),
    dec_width = gl$dec_width,
    k_evap = slow * if (still) gl$k_still else gl$k_evap,
    boils = rep_len(boils, n),
    evap_width = gl$evap_width,
    liquid_bp = liquid_bp,
    present = present,
    density = density,
    aff = affinity_matrix(world),
    conducts = as.numeric(liq$conducts),
    galv = slow * gl$gamma * volts,
    bath = slow * gl$k_bath,
    gate = rep_len(gate, n),
    heat = rep_len(100 * k$heat / capacity, n),
    rho = gl$rho,
    dry_slow = gl$dry_slow,
    dry_ml = 1
  )

  x0 <- c(vessel$free, vessel$bound, vessel$residue, numeric(n), liquids0, set_temp)
  out <- rk4_vessel(as.numeric(x0), minutes, par, !is.null(record))

  i_free <- seq_len(n)
  i_bound <- n + seq_len(n)
  i_res <- 2L * n + 1L
  i_evap <- 2L * n + 1L + seq_len(n)
  i_liq <- 3L * n + 1L + seq_len(3)
  i_temp <- 3L * n + 5L
  if (!is.null(record)) {
    snapshot <- function(x) {
      list(
        free = x[i_free], bound = x[i_bound], residue = x[i_res],
        volume = sum(x[i_liq] / density), temp = x[i_temp]
      )
    }
    record(0, snapshot(x0))
    colnames(out$path) <- names(x0)
    for (s in seq_along(out$times)) {
      record(out$times[s], snapshot(out$path[s, ]))
    }
  }
  x <- out$x
  names(x) <- names(x0)

  vessel$free <- x[i_free]
  vessel$bound <- x[i_bound]
  vessel$residue <- x[i_res]
  vessel$removed$essence <- vessel$removed$essence + x[i_evap]
  vessel$removed$liquids <- vessel$removed$liquids + (liquids0 - x[i_liq])
  vessel$liquids[] <- x[i_liq]
  vessel$temp <- x[i_temp]
  if (out$peak > set_temp + 20) {
    vessel$events <- c(vessel$events, "runaway")
  }
  dry_out(vessel)
}

#' Boiling point at a pressure
#'
#' Clausius-Clapeyron with Trouton's rule (a heat of vaporisation of 10.6
#' R T_b): 1 / T(P) = 1 / T_b - ln(P) / (10.6 T_b), in kelvin. At 0.1 atm,
#' water boils at about 33 degrees Celsius.
#' @param celsius Boiling points at 1 atm, degrees Celsius (`Inf` for never).
#' @param atm Pressure, atmospheres.
#' @returns Boiling points at `atm`, degrees Celsius.
#' @noRd
boiling_point <- function(celsius, atm) {
  if (atm == 1) {
    return(celsius)
  }
  (celsius + 273.15) / (1 - log(atm) / 10.6) - 273.15
}

#' Logistic function, 0 for an argument of -Inf
#' @param x A numeric vector.
#' @returns 1 / (1 + exp(-x)).
#' @noRd
logistic <- function(x) {
  1 / (1 + exp(-x))
}
