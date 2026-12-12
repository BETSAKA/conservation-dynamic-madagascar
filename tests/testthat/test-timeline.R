# Stage tests for the consolidated dynamic WDPA (09_consolidation_rules.qmd).
#
# Scope: temporal coherence of the state intervals, the IUCN inheritance rule
# for temporary states, identity of the international proxy sites,
# cross-artifact referential integrity, baseline representation, and pinned
# trajectories for the sites whose history was reconstructed in the
# December 2026 correction cycle. Snapshot counts live in test-snapshot.R.
#
# The pinned trajectories fail loudly when a correction cycle legitimately
# changes them: update the pins consciously together with the chapters, as
# for the published-snapshot values in data/id/snapshot_expected.csv.

has_d <- file.exists(repo_path("data", "dynamic_wdpa.rds"))
if (has_d) {
  dw <- load_dynamic_wdpa() |>
    sf::st_drop_geometry() |>
    tibble::as_tibble()
}

has_px <- file.exists(repo_path("data", "id", "international_wdpa_proxies.csv"))
if (has_px) {
  proxies <- readr::read_csv(
    repo_path("data", "id", "international_wdpa_proxies.csv"),
    col_types = "dc"
  )
}

test_that("dynamic_wdpa carries the core columns", {
  skip_if_not(has_d, "data/dynamic_wdpa.rds not built yet")
  for (col in c(
    "WDPAID",
    "state_id",
    "valid_from",
    "valid_to",
    "DESIG",
    "DESIG_TYPE",
    "IUCN_CAT",
    "STATUS",
    "STATUS_YR",
    "amendment_source",
    "zone_type"
  )) {
    expect_true(col %in% names(dw), label = paste("column", col))
  }
})

test_that("state_id encodes the site and its start date", {
  skip_if_not(has_d)
  expected <- paste0(
    dw$WDPAID,
    "_",
    ifelse(is.na(dw$valid_from), "NODATE", format(dw$valid_from, "%Y%m%d"))
  )
  expect_equal(dw$state_id, expected, label = "state_id format")
  keys <- dplyr::distinct(dw, state_id, zone_type, zone_name)
  expect_equal(nrow(keys), nrow(dw), label = "duplicate (state_id, zone) rows")
})

test_that("state intervals are coherent and non-overlapping", {
  skip_if_not(has_d)
  expect_false(any(is.na(dw$valid_from)), label = "states without valid_from")
  closed <- dplyr::filter(dw, !is.na(valid_to))
  expect_true(all(closed$valid_from < closed$valid_to))
  nonuniform <- dw |>
    dplyr::group_by(state_id) |>
    dplyr::summarise(
      n_from = dplyr::n_distinct(valid_from),
      n_to = dplyr::n_distinct(valid_to),
      .groups = "drop"
    ) |>
    dplyr::filter(n_from != 1L | n_to != 1L)
  expect_equal(
    nrow(nonuniform),
    0L,
    label = "states with mixed dates across zones"
  )
  overlapping <- dw |>
    dplyr::distinct(WDPAID, state_id, valid_from, valid_to) |>
    dplyr::group_by(WDPAID) |>
    dplyr::arrange(valid_from, .by_group = TRUE) |>
    dplyr::mutate(prev_to = dplyr::lag(valid_to)) |>
    dplyr::filter(dplyr::row_number() > 1) |>
    dplyr::filter(is.na(prev_to) | valid_from < prev_to) |>
    dplyr::ungroup()
  expect_equal(
    nrow(overlapping),
    0L,
    label = "overlapping or shadowed state intervals"
  )
})

test_that("temporary states never inherit an IUCN category", {
  skip_if_not(has_d)
  tmp <- dplyr::filter(dw, DESIG == "Protection Temporaire")
  expect_gt(nrow(tmp), 0L)
  # Rule introduced by commit 11fa6fd: temporary states do not inherit the
  # IUCN category of the baseline. No temporary amendment sets one explicitly
  # today; if a future temporary amendment ever carries an explicit IUCN_CAT,
  # update this pin together with the chapter rule.
  expect_true(
    all(tmp$IUCN_CAT == "Not Reported"),
    label = "temporary states with an inherited IUCN category"
  )
})

test_that("international proxy sites carry a national identity throughout", {
  skip_if_not(has_d)
  skip_if_not(has_px, "data/id/international_wdpa_proxies.csv missing")
  px_ids <- as.character(proxies$WDPAID)
  px <- dplyr::filter(dw, WDPAID %in% px_ids)
  expect_equal(dplyr::n_distinct(px$WDPAID), length(px_ids))
  expect_true(
    all(px$DESIG_TYPE == "National"),
    label = "proxy states with a non-national identity"
  )
})

test_that("amendments and legal texts only reference represented sites", {
  skip_if_not(has_d)
  skip_if_not(
    length(list.files(repo_path("data", "amendments"), pattern = "\\.yml$")) >
      0,
    "YAML registry not exported yet"
  )
  skip_if_not(file.exists(repo_path("data", "id", "legal_texts.rds")))
  out_ids <- unique(dw$WDPAID)
  am_missing <- setdiff(
    as.character(stats::na.omit(load_amendments()$wdpaid)),
    out_ids
  )
  expect_equal(
    am_missing,
    character(0),
    label = "amendments on unrepresented sites"
  )
  lt <- load_legal_texts()
  lt_missing <- setdiff(
    as.character(lt$WDPAID[!is.na(lt$WDPAID)]),
    out_ids
  )
  expect_equal(
    lt_missing,
    character(0),
    label = "legal texts on unrepresented sites"
  )
})

test_that("every baseline site is represented and amendment-free sites have one state", {
  skip_if_not(has_d)
  bl <- load_baseline_mdg()
  bl_ids <- unique(bl$WDPAID)
  out_ids <- unique(dw$WDPAID)
  expect_equal(
    setdiff(bl_ids, out_ids),
    character(0),
    label = "baseline sites missing from the output"
  )
  am_ids <- unique(as.character(stats::na.omit(load_amendments()$wdpaid)))
  no_am <- setdiff(bl_ids, am_ids)
  multi <- dw |>
    dplyr::filter(WDPAID %in% no_am) |>
    dplyr::distinct(WDPAID, state_id) |>
    dplyr::count(WDPAID) |>
    dplyr::filter(n != 1L)
  expect_equal(
    nrow(multi),
    0L,
    label = "amendment-free sites with several states"
  )
})

test_that("pinned trajectories of the December 2026 correction cycle hold", {
  skip_if_not(has_d)
  # last_temp_to: closing date of the last temporary state (NA when the site
  # never had one); perm_from: start of the open, permanent state.
  pins <- tibble::tribble(
    ~wdpaid     , ~n_states , ~last_temp_to , ~perm_from   , ~perm_desig                        , ~perm_iucn     ,
    "555697875" , 4L        , "2015-04-28"  , "2015-04-28" , "Paysage Harmonieux Protégé"       , "V"            ,
    "555697904" , 1L        , NA            , "2015-04-28" , "Paysage Harmonieux Protégé"       , "V"            ,
    "555697905" , 1L        , NA            , "2015-04-28" , "Reserve de Ressources Naturelles" , "VI"           ,
    "555697871" , 1L        , NA            , "2015-04-28" , "Complexe des Aires Protégées"     , "Not Reported" ,
    "555697906" , 4L        , "2015-04-28"  , "2015-04-28" , "Paysage Harmonieux Protégé"       , "V"            ,
    "555697907" , 4L        , "2015-04-28"  , "2015-04-28" , "Reserve de Ressources Naturelles" , "VI"           ,
    "555549450" , 4L        , "2015-05-05"  , "2015-05-05" , "Aire Protegee"                    , "Not Reported" ,
    "555790172" , 5L        , "2021-09-15"  , "2021-09-15" , "Aire Protegee"                    , "Not Reported" ,
    "555697908" , 2L        , "2015-04-28"  , "2015-04-28" , "Paysage Harmonieux Protégé"       , "V"            ,
    "902404"    , 4L        , "2015-05-05"  , "2015-05-05" , "Aire Protégée"                    , "Not Reported" ,
    "555547961" , 4L        , "2015-04-21"  , "2015-04-21" , "Paysage Harmonieux Protégé"       , "V"            ,
    "166880"    , 2L        , "2015-04-21"  , "2015-04-21" , "Paysage Harmonieux Protégé"       , "V"
  )
  for (i in seq_len(nrow(pins))) {
    p <- pins[i, ]
    tag <- paste("pin", p$wdpaid)
    site <- dplyr::filter(dw, WDPAID == p$wdpaid)
    states <- site |>
      dplyr::distinct(state_id, valid_from, valid_to) |>
      dplyr::arrange(valid_from)
    expect_equal(nrow(states), p$n_states, label = paste(tag, "state count"))
    open <- dplyr::filter(site, is.na(valid_to))
    expect_equal(
      dplyr::n_distinct(open$state_id),
      1L,
      label = paste(tag, "single open state")
    )
    expect_equal(
      unique(open$valid_from),
      as.Date(p$perm_from),
      label = paste(tag, "open state start")
    )
    expect_true(
      all(open$DESIG == p$perm_desig),
      label = paste(tag, "open DESIG")
    )
    expect_true(
      all(open$IUCN_CAT == p$perm_iucn),
      label = paste(tag, "open IUCN_CAT")
    )
    expect_true(
      all(open$DESIG_TYPE == "National"),
      label = paste(tag, "open DESIG_TYPE")
    )
    expect_true(
      all(open$STATUS == "Designated"),
      label = paste(tag, "open STATUS")
    )
    expect_true(
      all(open$STATUS_YR == format(as.Date(p$perm_from), "%Y")),
      label = paste(tag, "open STATUS_YR")
    )
    if (!is.na(p$last_temp_to)) {
      temps <- dplyr::filter(site, DESIG == "Protection Temporaire")
      expect_true(nrow(temps) > 0, label = paste(tag, "has temporary states"))
      expect_equal(
        max(temps$valid_to, na.rm = TRUE),
        as.Date(p$last_temp_to),
        label = paste(tag, "last temporary closure")
      )
    } else {
      expect_equal(
        sum(site$DESIG == "Protection Temporaire"),
        0L,
        label = paste(tag, "no temporary states")
      )
    }
  }
})
