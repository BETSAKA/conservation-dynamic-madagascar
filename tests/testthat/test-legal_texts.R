# Stage tests for the consolidated legal-text registry (03_legal_docs.qmd).
#
# Scope: internal consistency of data/id/legal_texts.rds and the identity of
# the decree-to-site links corrected or added in 03. Cross-artifact checks
# (every linked site represented in the final dataset) run later, in
# test-timeline.R, once 09_consolidation_rules.qmd has produced it.
#
# Pinned counts (blanket arrete cohorts, vocabulary) fail loudly when the
# corpus legitimately evolves: update them consciously together with the
# chapter, as for the published-snapshot values.

has_lt <- file.exists(repo_path("data", "id", "legal_texts.rds"))
if (has_lt) {
  lt <- load_legal_texts()
}

test_that("legal_texts is present and structurally complete", {
  skip_if_not(has_lt, "data/id/legal_texts.rds not built yet")
  expect_gt(nrow(lt), 0L)
  for (col in c(
    "date_texte",
    "ap_nom_texte",
    "WDPA_NAME",
    "WDPAID",
    "type_texte",
    "num_texte",
    "id_texte",
    "objet_texte",
    "type_decision",
    "date_jo",
    "etat_texte",
    "notes_texte",
    "html_fr"
  )) {
    expect_true(col %in% names(lt), label = paste("column", col))
  }
})

test_that("every decision row carries a text number and a plausible date", {
  skip_if_not(has_lt)
  expect_false(any(is.na(lt$num_texte)), label = "rows without num_texte")
  expect_false(any(is.na(lt$date_texte)), label = "rows without date_texte")
  expect_true(all(lt$date_texte >= as.Date("1900-01-01")))
  expect_true(all(lt$date_texte <= Sys.Date()))
})

test_that("no (num_texte, WDPAID) pair is duplicated", {
  skip_if_not(has_lt)
  dupes <- lt |>
    dplyr::filter(!is.na(WDPAID)) |>
    dplyr::count(num_texte, WDPAID) |>
    dplyr::filter(n > 1)
  expect_equal(nrow(dupes), 0L, label = "duplicated (num_texte, WDPAID) pairs")
})

test_that("unmatched rows stay a bounded, documented minority", {
  skip_if_not(has_lt)
  # Rows with NA WDPAID are decisions the conversion table could not attach
  # to a site; 07_curation.qmd lists them as excluded temporary protections.
  # Bound rather than pin: a legitimate future match reduces the count.
  expect_lte(sum(is.na(lt$WDPAID)), 8L)
})

test_that("type_decision values belong to the known vocabulary", {
  skip_if_not(has_lt)
  allowed <- c(
    "creation_definitive",
    "mise_protection_temporaire",
    "delegation_gestion",
    "modifiant",
    "modifiant, delegation_gestion",
    "modifiant, mise_protection_temporaire",
    "modifiant, prorogation, mise_protection_temporaire",
    "prorogation, mise_protection_temporaire",
    "creation_definitive, modifiant"
  )
  unexpected <- setdiff(unique(lt$type_decision), allowed)
  expect_equal(unexpected, character(0), label = "unknown type_decision values")
})

test_that("blanket temporary-protection arretes cover their full cohorts", {
  skip_if_not(has_lt)
  sites_of <- function(num) {
    lt |>
      dplyr::filter(num_texte == num, !is.na(WDPAID)) |>
      dplyr::distinct(WDPAID) |>
      dplyr::pull(WDPAID)
  }
  coh08 <- sites_of("18633/2008")
  coh10 <- sites_of("52005/2010")
  coh13 <- sites_of("9874/2013")
  expect_length(coh08, 48L)
  expect_length(coh10, 48L)
  expect_length(coh13, 48L)
  expect_true(all(coh10 %in% coh08))
  expect_true(all(coh13 %in% coh08))
  # Each arrêté also carries exactly one unlinked row holding the annexed
  # list of sites (the digitized texts have no per-site annex to attach it
  # to). COMATSA Sud, the 49th site of the cohort, has no row at all.
  expect_equal(sum(lt$num_texte == "18633/2008" & is.na(lt$WDPAID)), 1L)
  expect_equal(sum(lt$num_texte == "52005/2010" & is.na(lt$WDPAID)), 1L)
  expect_equal(sum(lt$num_texte == "9874/2013" & is.na(lt$WDPAID)), 1L)
})

test_that("decree 2015-782 (complexe CAPAM) is expanded to its five components", {
  skip_if_not(has_lt)
  rows <- lt |>
    dplyr::filter(num_texte == "2015-782", !is.na(WDPAID))
  expect_setequal(
    rows$WDPAID,
    c(555697871, 555697904, 555697905, 555697906, 555697907)
  )
})

test_that("decree 2015-758 belongs to Ambondrobe, decree 2015-759 to Loky Manambato", {
  skip_if_not(has_lt)
  # The CNLEGIS metadata defect that carried Loky Manambato's title in the
  # objet of decree 2015-758 is corrected in 03_legal_docs.qmd, which also
  # adds the whole decree 2015-759 row manually (integral text to re-scrape).
  w758 <- lt |>
    dplyr::filter(num_texte == "2015-758", !is.na(WDPAID)) |>
    dplyr::pull(WDPAID)
  w759 <- lt |>
    dplyr::filter(num_texte == "2015-759", !is.na(WDPAID)) |>
    dplyr::pull(WDPAID)
  expect_setequal(w758, 555697875)
  expect_setequal(w759, 555697908)
  objet758 <- lt |>
    dplyr::filter(num_texte == "2015-758") |>
    dplyr::pull(objet_texte)
  expect_false(
    any(grepl("Loky", objet758)),
    label = "2015-758 objet still carries Loky's title"
  )
  expect_true(
    all(grepl("Ambondrobe", objet758)),
    label = "2015-758 objet names Ambondrobe"
  )
  html758 <- lt |>
    dplyr::filter(num_texte == "2015-758", !is.na(html_fr)) |>
    dplyr::pull(html_fr)
  expect_true(
    all(grepl("Ambondrobe", html758)),
    label = "2015-758 integral text names Ambondrobe"
  )
})

test_that("Ankafobe texts are not mislinked to Angavo", {
  skip_if_not(has_lt)
  ankafobe_texts <- lt |>
    dplyr::filter(num_texte %in% c("2021-919", "23548/2018"), !is.na(WDPAID))
  expect_gte(nrow(ankafobe_texts), 2L)
  expect_true(all(ankafobe_texts$WDPAID == 555790172))
  mislinked <- lt |>
    dplyr::filter(
      WDPAID == 555549450,
      num_texte %in% c("2021-919", "23548/2018")
    )
  expect_equal(nrow(mislinked), 0L, label = "Ankafobe texts still on Angavo")
})
