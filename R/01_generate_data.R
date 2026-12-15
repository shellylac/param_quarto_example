profile_hhs <- c("Metro North", "Metro South", "Gold Coast", "Sunshine Coast")
profile_state <- "Queensland"
profile_years <- 2006:2025
profile_domains <- c("smoking", "alcohol", "cancer", "immunisation")
profile_files <- c(
  "demographics",
  "hospitalisations",
  "hosp_causes",
  "pph",
  paste0("best_buys_", profile_domains)
)
profile_age_groups <- c("0–14", "15–29", "30–44", "45–59", "60–74", "75+")
profile_pph <- c("Total", "Acute", "Chronic", "Vaccine-preventable")

# AIHW, Cervical screening in Australia 2005–2006, table D1 (ABS 2002).
standard_2001 <- tibble::tibble(
  age = seq(0L, 85L, 5L),
  standard_n = c(
    1282357,
    1351664,
    1353177,
    1352745,
    1302412,
    1407081,
    1466615,
    1492204,
    1479257,
    1358594,
    1300777,
    1008799,
    822024,
    682513,
    638380,
    519356,
    330050,
    265235
  )
)

pool_state <- function(x, keys, values) {
  state <- x |>
    dplyr::group_by(dplyr::across(dplyr::all_of(keys))) |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(values), sum),
      .groups = "drop"
    ) |>
    dplyr::mutate(hhs_name = profile_state)
  dplyr::bind_rows(dplyr::filter(x, hhs_name %in% profile_hhs), state)
}

age_standardise <- function(x, keys) {
  pooled <- pool_state(x, c(keys, "age"), c("count", "denominator"))
  ref <- pooled |>
    dplyr::filter(hhs_name == profile_state) |>
    dplyr::select(
      dplyr::all_of(c(keys, "age")),
      state_count = count,
      state_n = denominator
    )
  # For HHS minus Queensland, both estimates contain the HHS counts. Treat
  # HHS and rest-of-state events as independent Poisson counts within age.
  pooled |>
    dplyr::left_join(ref, by = c(keys, "age")) |>
    dplyr::left_join(standard_2001, by = "age") |>
    dplyr::group_by(hhs_name, dplyr::across(dplyr::all_of(keys))) |>
    dplyr::mutate(w = standard_n / sum(standard_n)) |>
    dplyr::summarise(
      asr_per_100k = 1e5 * sum(w * count / denominator),
      se = 1e5 * sqrt(sum(w^2 * count / denominator^2)),
      contrast_se = 1e5 *
        sqrt(sum(
          w^2 *
            (count *
              (1 / denominator - 1 / state_n)^2 +
              (state_count - count) / state_n^2)
        )),
      count = sum(count),
      denominator = sum(denominator),
      .groups = "drop"
    ) |>
    dplyr::mutate(
      estimate = asr_per_100k,
      lower_ci = pmax(0, estimate - stats::qnorm(.975) * se),
      upper_ci = estimate + stats::qnorm(.975) * se,
      contrast_se = dplyr::if_else(
        hhs_name == profile_state,
        NA_real_,
        contrast_se
      ),
      unit = "per 100,000"
    ) |>
    dplyr::select(-se)
}

with_persons <- function(x, keys) {
  x |>
    dplyr::group_by(hhs_name, dplyr::across(dplyr::all_of(keys))) |>
    dplyr::summarise(
      count = sum(count),
      denominator = sum(denominator),
      .groups = "drop"
    ) |>
    dplyr::mutate(sex = "Persons") |>
    dplyr::bind_rows(x)
}

equity_margins <- function(x, by, values) {
  dimensions <- c("seifa_quintile", "aria_category", "first_nations_status")
  purrr::map(c("None", dimensions), function(dimension) {
    group <- if (dimension == "None") character() else dimension
    x |>
      dplyr::group_by(dplyr::across(dplyr::all_of(c("hhs_name", by, group)))) |>
      dplyr::summarise(
        dplyr::across(dplyr::all_of(values), sum),
        .groups = "drop"
      ) |>
      dplyr::mutate(equity_dimension = dimension)
  }) |>
    dplyr::bind_rows()
}

with_schema <- function(data) {
  blank <- list(
    sex = "Persons",
    age_group = "All ages",
    seifa_quintile = NA_character_,
    aria_category = NA_character_,
    first_nations_status = NA_character_,
    equity_dimension = "None",
    denominator = NA_real_,
    asr_per_100k = NA_real_,
    lower_ci = NA_real_,
    upper_ci = NA_real_
  )
  for (name in setdiff(names(blank), names(data))) {
    data[[name]] <- blank[[name]]
  }
  dplyr::relocate(
    data,
    hhs_name,
    year,
    sex,
    age_group,
    equity_dimension,
    seifa_quintile,
    aria_category,
    first_nations_status,
    indicator_category,
    count,
    denominator,
    asr_per_100k,
    estimate,
    lower_ci,
    upper_ci,
    unit
  )
}

generate_profile_data <- function(data_dir = "data", seed = 20251215L) {
  dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)
  withr::with_seed(seed, {
    regions <- tibble::tibble(
      hhs_name = c(profile_hhs, "Rest of Queensland"),
      pop_2025 = c(1080000, 1250000, 710000, 470000, 2150000),
      growth = c(.019, .021, .025, .025, .013),
      ageing = c(.015, -.155, .095, .275, .015),
      first_nations = c(.025, .032, .024, .028, .073),
      overseas = c(.28, .36, .30, .22, .19),
      other_language = c(.18, .29, .15, .07, .09),
      acute_factor = c(.955, 1.025, 1.015, .960, 1.030),
      prevention_factor = c(.90, 1.02, .92, .87, 1.10),
      risk_shift = c(-.012, .004, -.006, -.016, .018),
      seifa = list(
        c(.12, .19, .22, .24, .23),
        c(.25, .22, .19, .18, .16),
        c(.12, .21, .22, .24, .21),
        c(.13, .23, .26, .23, .15),
        c(.24, .23, .21, .18, .14)
      ),
      aria = list(
        c(.94, .06, 0, 0, 0),
        c(.98, .02, 0, 0, 0),
        c(.98, .02, 0, 0, 0),
        c(.77, .23, 0, 0, 0),
        c(.33, .37, .22, .05, .03)
      )
    )
    age_pop <- tidyr::expand_grid(
      hhs_name = regions$hhs_name,
      year = profile_years,
      age = standard_2001$age,
      sex = c("Males", "Females")
    ) |>
      dplyr::left_join(regions, by = "hhs_name") |>
      dplyr::left_join(standard_2001, by = "age") |>
      dplyr::group_by(hhs_name, year) |>
      dplyr::mutate(
        t = (year - min(profile_years)) / diff(range(profile_years)),
        age_mass = standard_n *
          exp((age - 35) / 23 * (ageing - .19 * (1 - t))) *
          dplyr::if_else(sex == "Females", 1 + .013 * pmax(0, age - 65), 1),
        denominator = round(
          pop_2025 /
            (1 + growth)^(max(profile_years) - year) *
            age_mass /
            sum(age_mass)
        ),
        age_group = profile_age_groups[pmin(6L, age %/% 15L + 1L)]
      ) |>
      dplyr::ungroup()

    demographics <- age_pop |>
      dplyr::group_by(hhs_name, year) |>
      dplyr::summarise(
        population = sum(denominator),
        aged_65_plus = sum(denominator[age >= 65L]),
        first_nations = round(population * dplyr::first(first_nations)),
        seifa_q1_q2 = round(population * sum(seifa[[1]][1:2])),
        born_overseas = round(population * dplyr::first(overseas)),
        language_other_than_english = round(
          population * dplyr::first(other_language)
        ),
        ed_presentations = stats::rpois(
          1,
          population *
            (.27 + .065 * dplyr::first(t)) *
            dplyr::first(acute_factor)
        ),
        .groups = "drop"
      )
    demographic_flows <- setdiff(names(demographics), c("hhs_name", "year"))
    demographics <- pool_state(demographics, "year", demographic_flows) |>
      tidyr::pivot_longer(
        dplyr::all_of(demographic_flows),
        names_to = "indicator_category",
        values_to = "count"
      ) |>
      dplyr::mutate(
        population = count[indicator_category == "population"],
        .by = c(hhs_name, year)
      ) |>
      dplyr::mutate(
        unit = dplyr::if_else(
          indicator_category %in% c("population", "ed_presentations"),
          "count",
          "%"
        ),
        denominator = dplyr::if_else(unit == "%", population, NA_real_),
        estimate = dplyr::if_else(
          unit == "%",
          100 * count / population,
          as.double(count)
        )
      ) |>
      dplyr::select(-population)

    acute <- age_pop |>
      dplyr::mutate(
        rate = c(
          .32,
          .22,
          .17,
          .14,
          .19,
          .25,
          .29,
          .31,
          .34,
          .39,
          .47,
          .55,
          .65,
          .76,
          .93,
          1.08,
          1.23,
          1.48
        )[age / 5 + 1] *
          acute_factor *
          (1 + .26 * t + .015 * sin(year * .9)) *
          dplyr::if_else(year == 2020, .91, 1) *
          dplyr::case_when(
            sex == "Females" & age >= 20 & age <= 40 ~ 1.56,
            sex == "Males" & age >= 45 ~ 1.14,
            TRUE ~ 1
          ),
        count = stats::rpois(dplyr::n(), rate * denominator)
      ) |>
      dplyr::select(hhs_name, year, age, sex, age_group, denominator, count)
    acute_sex <- with_persons(acute, c("year", "age")) |>
      dplyr::select(-age_group)
    acute_age <- acute |>
      dplyr::group_by(hhs_name, year, age, age_group) |>
      dplyr::summarise(
        count = sum(count),
        denominator = sum(denominator),
        .groups = "drop"
      ) |>
      dplyr::mutate(sex = "Persons")
    hospitalisations <- dplyr::bind_rows(
      age_standardise(acute_sex, c("year", "sex")) |>
        dplyr::mutate(age_group = "All ages"),
      age_standardise(acute_age, c("year", "sex", "age_group"))
    ) |>
      dplyr::mutate(indicator_category = "All-cause hospitalisations")

    chapters <- tibble::tribble(
      ~chapter_code , ~indicator_category                 , ~share ,
      "Z00–Z99"     , "Factors influencing health status" , .191   ,
      "K00–K93"     , "Digestive system"                  , .139   ,
      "C00–D48"     , "Neoplasms"                         , .107   ,
      "S00–T98"     , "Injury and poisoning"              , .090   ,
      "I00–I99"     , "Circulatory system"                , .084   ,
      "M00–M99"     , "Musculoskeletal system"            , .079   ,
      "N00–N99"     , "Genitourinary system"              , .058   ,
      "J00–J99"     , "Respiratory system"                , .052   ,
      "O00–O99"     , "Pregnancy and childbirth"          , .047   ,
      "R00–R99"     , "Symptoms and signs"                , .043   ,
      "F00–F99"     , "Mental and behavioural disorders"  , .033   ,
      "A00–B99"     , "Infectious and parasitic diseases" , .027   ,
      "E00–E90"     , "Endocrine and metabolic disorders" , .025   ,
      NA_character_ , "Other chapters (combined)"         , .025
    )
    hosp_causes <- acute |>
      dplyr::filter(year == max(profile_years)) |>
      dplyr::summarise(total = sum(count), .by = c(hhs_name, year)) |>
      dplyr::mutate(
        details = purrr::map2(total, hhs_name, function(n, region) {
          shift <- switch(
            region,
            "Metro South" = .010,
            "Gold Coast" = .018,
            "Sunshine Coast" = -.015,
            0
          )
          p <- chapters$share + c(rep(0, 3), shift, -shift, rep(0, 9))
          dplyr::mutate(
            chapters,
            count = as.vector(stats::rmultinom(1L, n, p))
          ) |>
            dplyr::select(-share)
        })
      ) |>
      dplyr::select(-total) |>
      tidyr::unnest(details) |>
      pool_state(c("year", "chapter_code", "indicator_category"), "count") |>
      dplyr::mutate(estimate = as.double(count), unit = "count")

    persons <- age_pop |>
      dplyr::select(-sex, -age_mass, -standard_n) |>
      dplyr::mutate(
        denominator = sum(denominator),
        .by = c(hhs_name, year, age)
      ) |>
      dplyr::distinct(hhs_name, year, age, .keep_all = TRUE)
    pph_age <- persons |>
      tidyr::uncount(5, .id = "q") |>
      dplyr::mutate(
        denominator = round(denominator * purrr::map2_dbl(seifa, q, `[[`)),
        seifa_quintile = paste0("Q", q),
        age_curve = 1 + (age / 55)^2 + .65 * (age < 10),
        acute = .0061 * age_curve * (1.10 - .025 * q) * (1 + .095 * t),
        chronic = .0042 *
          (.40 + (age / 46)^2) *
          (1.35 - .10 * q) *
          (1 + (.14 + .055 * (5 - q)) * t),
        vaccine = .0012 *
          age_curve *
          (1.17 - .055 * q) *
          (1 - .20 * t) *
          dplyr::if_else(year %in% 2020:2021, .61, 1)
      ) |>
      dplyr::select(
        hhs_name,
        year,
        age,
        seifa_quintile,
        denominator,
        prevention_factor,
        acute,
        chronic,
        vaccine
      ) |>
      tidyr::pivot_longer(
        c(acute, chronic, vaccine),
        names_to = "indicator_category",
        values_to = "rate"
      ) |>
      dplyr::mutate(
        count = stats::rpois(
          dplyr::n(),
          rate * denominator * prevention_factor
        ),
        indicator_category = profile_pph[
          match(indicator_category, c("acute", "chronic", "vaccine")) + 1L
        ]
      ) |>
      dplyr::select(-rate, -prevention_factor)
    pph_age <- pph_age |>
      dplyr::summarise(
        count = sum(count),
        denominator = dplyr::first(denominator),
        .by = c(hhs_name, year, age, seifa_quintile)
      ) |>
      dplyr::mutate(indicator_category = "Total") |>
      dplyr::bind_rows(pph_age)
    pph <- dplyr::bind_rows(
      pph_age |>
        dplyr::summarise(
          count = sum(count),
          denominator = sum(denominator),
          .by = c(hhs_name, year, age, indicator_category)
        ) |>
        age_standardise(c("year", "indicator_category")) |>
        dplyr::mutate(equity_dimension = "None"),
      age_standardise(
        pph_age,
        c("year", "indicator_category", "seifa_quintile")
      ) |>
        dplyr::mutate(equity_dimension = "seifa_quintile")
    )

    equity <- persons |>
      tidyr::uncount(5, .id = "q") |>
      tidyr::uncount(5, .id = "remote") |>
      tidyr::uncount(2, .id = "identity") |>
      dplyr::mutate(
        seifa_quintile = paste0("Q", q),
        aria_category = c(
          "Major cities",
          "Inner regional",
          "Outer regional",
          "Remote",
          "Very remote"
        )[remote],
        first_nations_status = c("First Nations", "Non-First Nations")[
          identity
        ],
        weight = purrr::map2_dbl(seifa, q, `[[`) *
          purrr::map2_dbl(aria, remote, `[[`) *
          dplyr::if_else(identity == 1L, first_nations, 1 - first_nations),
        equity_n = round(denominator * weight)
      ) |>
      dplyr::filter(weight > 0, equity_n > 0)
    equity_keys <- c(
      "equity_dimension",
      "seifa_quintile",
      "aria_category",
      "first_nations_status"
    )

    # Simulate percentage metrics from binomial counts. Survey n is an illustrative
    # effective sample; register-style coverage uses a synthetic eligible cohort.
    percentage <- function(x, n, p, category, expected = 1) {
      x |>
        dplyr::mutate(
          denominator = round({{ n }}),
          count = stats::rbinom(
            dplyr::n(),
            denominator,
            pmax(.001, pmin(.995, {{ p }}))
          )
        ) |>
        equity_margins("year", c("count", "denominator")) |>
        pool_state(c("year", equity_keys), c("count", "denominator")) |>
        dplyr::filter(denominator > 0) |>
        dplyr::mutate(
          proportion = count / denominator,
          z = stats::qnorm(.975),
          centre = proportion + z^2 / (2 * denominator),
          margin = z *
            sqrt(
              proportion *
                (1 - proportion) /
                denominator +
                z^2 / (4 * denominator^2)
            ),
          adjust = 100 / expected / (1 + z^2 / denominator),
          estimate = 100 * proportion / expected,
          lower_ci = pmax(0, (centre - margin) * adjust),
          upper_ci = (centre + margin) * adjust,
          unit = "%",
          indicator_category = category
        ) |>
        dplyr::select(-proportion, -z, -centre, -margin, -adjust)
    }
    adults <- dplyr::filter(equity, age >= 20)
    smoking <- percentage(
      adults,
      equity_n * .016,
      .196 -
        .109 * t +
        risk_shift +
        .016 * (3 - q) +
        .016 * (remote - 1) +
        .068 * (identity == 1) -
        .026 * (age >= 65),
      "Daily smoking (20+)"
    )
    alcohol <- percentage(
      adults,
      equity_n * .018,
      .262 -
        .055 * t +
        risk_shift -
        .005 * (3 - q) +
        .011 * (remote - 1) +
        .018 * (identity == 1) -
        .035 * (age >= 65),
      "Risky alcohol use (20+)"
    )
    incidence <- equity |>
      dplyr::mutate(
        denominator = equity_n,
        count = stats::rpois(
          dplyr::n(),
          denominator *
            (.00018 + .028 * (age / 85)^4) *
            (1 +
              .045 * sin(pi * t) -
              .035 * t +
              2 * risk_shift +
              .033 * (3 - q) +
              .03 * (remote - 1) +
              .12 * (identity == 1))
        )
      ) |>
      equity_margins(c("year", "age"), c("count", "denominator")) |>
      age_standardise(c("year", equity_keys)) |>
      dplyr::mutate(indicator_category = "All-cancer incidence")
    survival <- percentage(
      equity,
      equity_n * (.00018 + .028 * (age / 85)^4),
      .90 *
        (.628 +
          .106 * t -
          .011 * (3 - q) -
          .014 * (remote - 1) -
          .041 * (identity == 1) -
          .038 * (age >= 75) -
          risk_shift),
      "Five-year relative survival",
      expected = .90
    ) |>
      dplyr::mutate(cohort_year = year - 5L)
    immunisation <- dplyr::bind_rows(
      percentage(
        dplyr::filter(equity, age == 0),
        equity_n / 5,
        .907 +
          .037 * t -
          .019 * pmax(0, (t - .80) / .20) -
          .5 * risk_shift -
          .007 * (3 - q) -
          .012 * (remote - 1) -
          .025 * (identity == 1),
        "Fully immunised at age 2"
      ),
      percentage(
        dplyr::filter(equity, age >= 65),
        equity_n,
        .635 +
          .074 * t +
          .022 * (age >= 75) -
          .7 * risk_shift -
          .011 * (3 - q) -
          .018 * (remote - 1) -
          .029 * (identity == 1),
        "Influenza vaccination (65+)"
      )
    )
    files <- list(
      demographics = demographics,
      hospitalisations = hospitalisations,
      hosp_causes = hosp_causes,
      pph = pph,
      best_buys_smoking = smoking,
      best_buys_alcohol = alcohol,
      best_buys_cancer = dplyr::bind_rows(incidence, survival),
      best_buys_immunisation = immunisation
    )
    purrr::iwalk(files, function(data, name) {
      saveRDS(
        with_schema(data),
        file.path(data_dir, paste0(name, ".rds")),
        version = 3
      )
    })
    invisible(names(files))
  })
}
