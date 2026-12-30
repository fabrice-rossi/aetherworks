
<!-- README.md is generated from README.Rmd. Please edit that file -->

# aetherworks

<!-- badges: start -->

<!-- badges: end -->

Aetherworks is a simulated alchemy world, made for a course on
unsupervised learning. In a world, a few hidden essences and eight laws
determine everything that can be observed: the traits of an ingredient,
the spectrum of a brew, the potion that a recipe gives. The work of the
course is to find this hidden structure from the observations.

The [web page of the course](https://aetherworks.apiacoa.org) gives its
two books: the *world guide*, about the course, and *A Treatise on the
Turning Wheel*, about the world and its laws.

The package has two sides:

- **the canonical world**, on your computer: a world to practise on,
  where everything is open. The functions whose names start with
  `canon_` show what it is made of, brew in it, read its bodies with the
  instruments, and give its records with their truth;
- **your own world**, on the course server: the functions whose names
  start with `aw_` read its records and hand in your answers.

## Installation

Install the package from its R-universe repository, with its suggested
packages: httr2 for the course server, ggplot2 and patchwork for the
drawings.

``` r
install.packages(
  "aetherworks",
  repos = c("https://fabrice-rossi.r-universe.dev", "https://cloud.r-project.org"),
  dependencies = TRUE
)
```

On Windows and macOS, with the current version of R or the one before,
this installs a compiled package: no compiler is needed. The package
needs R 4.3 or later.

The package holds compiled code. On Linux, and wherever it is installed
from its sources, it needs a C++ compiler: the package `r-base-dev` or
its equivalent on Linux,
[Rtools](https://cran.r-project.org/bin/windows/Rtools/) on Windows, and
the Xcode command line tools on macOS (`xcode-select --install` in a
terminal). The sources are on GitHub:

``` r
# install.packages("pak")
pak::pak("fabrice-rossi/aetherworks", dependencies = TRUE)
```

## The canonical world

A world holds some of the twelve essences of `essence_pool()`, placed on
a circle, its wheel. Heat changes each essence into the next one. The
canonical world hides nothing: three tables give its essences, in the
order of its wheel, its ingredients and its potions.

``` r
library(tidyverse)
library(aetherworks)
canon_essences() |> select(essence:decomposes)
#>        essence elusive gate             catalyst boils decomposes
#> 1   phlogiston   FALSE 0.02            red_nitre   160        280
#> 2        vapor   FALSE 1.00                 <NA>    90        200
#> 3       aether    TRUE 0.02 bright_electrum_calx   110        170
#> 4 quintessence   FALSE 1.00                 <NA>   240        150
#> 5          sal   FALSE 1.00                 <NA>   Inf        Inf
#> 6       ferrum   FALSE 1.00                 <NA>   Inf        Inf
```

A gram of an ingredient holds some essences and filler, an inert matter
that only dilutes them. A part of the essence is bound: it does not
change until grinding or heat frees it. The table gives the grams of
each essence, the share of them that is bound (`bound`) and the grams of
filler.

``` r
canon_ingredients() |> slice_head(n = 4)
#>            id    kind  phlogiston        vapor aether quintessence        sal      ferrum
#> 1 tough_slate mineral 0.424334169 0.0146609125      0  0.002459722 0.03337594 0.018671888
#> 2  glim_borax mineral 0.009744817 0.0035635050      0  0.001923228 0.24265039 0.003732324
#> 3   pale_alum mineral 0.002866047 0.0029411217      0  0.002254382 0.14798832 0.014297623
#> 4   red_nitre mineral 0.304419689 0.0006879772      0  0.004284445 0.01775191 0.007748925
#>       bound    filler
#> 1 0.6579496 0.5064974
#> 2 0.8808625 0.7383857
#> 3 0.8749146 0.8296525
#> 4 0.7950569 0.6651071
```

## Brewing

A recipe is a sequence of operations on a vessel: `add()`, `grind()`,
`dissolve()`, `heat()`, `distill()`, `galvanize()`, `quench()` and a few
others. `canon_brew()` brews it by the laws of the world, and tells
which potion it gives, if any, and its grade.

``` r
tonic <- recipe() |>
  add("ember_mica", 19.2) |>
  add("pale_alum", 4.8) |>
  grind(3) |>
  dissolve("water", 200) |>
  heat(80, 20)
tonic
#> <aw_recipe> ember_mica:19.2|pale_alum:4.8|G3|S:water:200|H80:20
canon_brew(tonic)
#> <aw_outcome> sal_ferrum, Brass Skin Tonic (refined) 
#>   potency 3.07   toxicity 0.01   stability 60 days
#>   colour #AD906D
```

A recipe prints as its signature: the same operations, on one line.
`canon_potions()` gives the signature of a recipe for each potion, and
the functions that brew take it as well as a recipe. `canon_steps()`
gives what the vessel holds after each step, and `canon_plot()` draws a
brew through time.

``` r
salve <- canon_potions() |>
  filter(potion == "sal_phlogiston") |>
  pull(recipe)
salve
#> [1] "dried_dye_gland:18|glim_borax:16|red_nitre:4|G3|V2:20|H80:20|D:res:40:20:0.1|Q"
canon_plot(salve)
```

<img src="man/figures/README-path-1.png" alt="A brew followed through its steps: the free essences, the residue, the liquids and the temperature." width="100%" />

## Instruments

The instruments read any body, an ingredient or a brew. `canon_assay()`
gives its state and the traits of its dry matter, `canon_acidity()` its
pH, and `canon_loss_on_heating()` what it loses in an open dish.
`canon_aetheroscope()` gives the light that it absorbs on 200 channels,
and `canon_examine()` its colour, its viscosity, its smells and its
effects. Every reading is noisy, and `set.seed()` makes it repeatable.

``` r
set.seed(1)
two <- c("ember_mica", "pale_alum")
canon_assay(two) |> select(id:hardness)
#>           id texture liquid liquid_share  colour_r  colour_g  colour_b  density hardness
#> 1 ember_mica  powder   none            0 0.7319843 0.5935782 0.4386915 1.787466 5.386773
#> 2  pale_alum  powder   none            0 0.8725212 0.8186661 0.7139341 1.507663 9.262122
canon_acidity(two)
#>           id        ph
#> 1 ember_mica  5.583109
#> 2  pale_alum 11.968143
# what they hold, which no instrument tells
canon_contents(two)
#>           id   phlogiston        vapor aether quintessence        sal      ferrum
#> 1 ember_mica 0.0074650465 0.0001617654      0 9.428565e-05 0.06683703 0.064651461
#> 2  pale_alum 0.0003585006 0.0003678914      0 2.819903e-04 0.01851118 0.001788424
#>       bound residue    filler water oil mercury
#> 1 0.2082244       0 0.6525660     0   0       0
#> 2 0.1490395       0 0.8296525     0   0       0
```

## The records of the course

Each week of the course examines records of your world. `canon_data()`
gives the same records for the canonical world, with their truth: try a
method here, where the answer is known, before you use it on your own
world.

``` r
cabinet <- canon_data("week1")
dim(cabinet)
#> [1] 210  46
cabinet |> select(id:density) |> slice_head(n = 4)
#>     id              name    district  colour_r  colour_g  colour_b  density
#> 1 s001 ground_green_beak  iron_hills 0.4035804 0.5730759 0.2407334 1.424651
#> 2 s002   dried_dye_gland ashen_moors 0.5902341 0.5560791 0.3180994 1.359066
#> 3 s003 red_zinc_turnings ashen_moors 0.8358865 0.4472447 0.1963084 1.398911
#> 4 s004 ground_ochre_bone ashen_moors 0.7848908 0.5155268 0.3141886 1.291258
practice <- canon_data("week1", truth = TRUE)
as_tibble(practice$truth$a) |> slice_head(n = 4)
#> # A tibble: 4 × 5
#>   phlogiston   vapor quintessence      sal   ferrum
#>        <dbl>   <dbl>        <dbl>    <dbl>    <dbl>
#> 1      0.132 0.00143    0.427     0.0629   0.00295 
#> 2      0.168 0.0829     0.101     0.0293   0.0424  
#> 3      0.554 0.0152     0.0000927 0.00190  0.00966 
#> 4      0.285 0.0608     0.0110    0.000283 0.000577
```

## Your own world

Each student has a world of their own on the course server. Its records
have the columns of the canonical ones, and its truth stays on the
server, which scores the answers.

``` r
# the address and the token that the instructor sent you
aw_connect("https://<address of the course server>", "<your token>")
aw_purse()                 # your attempts and the deadlines
mine <- aw_data("week1")   # your own cabinet
aw_submit("week1", answer) # scored against your world
```

Setting `AETHERWORKS_URL` and `AETHERWORKS_TOKEN` in your `~/.Renviron`
file connects every session and keeps the token out of your scripts
(`?aw_connect`). Your token is yours alone: never share it.

## The functions

| Functions | What they give |
|----|----|
| **Your own world, on the course server** |  |
| `aw_connect()`, `aw_purse()` | the connection; your attempts, your scores and the deadlines |
| `aw_data()`, `aw_reading()` | the records of each week and the Guild’s publications; a reading on request |
| `aw_submit()` | an answer handed in, and its score |
| **The canonical world, on your computer** |  |
| `canon_data()` | its records of each week, with their truth |
| `canon_essences()`, `canon_ingredients()`, `canon_potions()`, `canon_signatures()` | what it is made of |
| `canon_brew()`, `canon_steps()`, `canon_plot()`, `canon_shelf_life()` | a recipe brewed, followed step by step, drawn, and kept |
| `canon_contents()` | what an ingredient or a brew holds |
| `canon_assay()`, `canon_acidity()`, `canon_loss_on_heating()`, `canon_examine()`, `canon_aetheroscope()` | the instruments |
| **Recipes** |  |
| `recipe()`, `add()`, `grind()`, `dissolve()`, `heat()`, `pressurize()`, `seal()`, `distill()`, `galvanize()`, `quench()`, `decant()`, `blend()`, `rest()` | the operations of a recipe |
| `recipe_signature()`, `parse_signature()` | the signature of a recipe, and the recipe of a signature |
| **What holds in every world** |  |
| `essence_pool()`, `liquids()`, `ingredient_kinds()`, `districts()` | the twelve essences, the three liquids, the kinds of ingredient and the districts |
| `assay_traits()`, `sense_panels()`, `expected_effects()` | the traits of an assay, the smell and taste panels, and how much each essence raises or lowers the readings that follow a law |
| `guild_scores()` | the Guild’s scores of the essences, from the readings of a record and the publication after week 1 |
| `source_id()` | the identifier of the installed version, to give when you report a problem |

`help(package = "aetherworks")` lists them all. One set of functions,
the engine, computes the laws and the instruments of every world:
`?engine` presents them.

## Licence

GPL (\>= 3).
