# Unit tests for the MED_ADMIN derivation helpers. Synthea has no medication
# administration file, so these carry the whole burden of turning an RxNorm
# drug name into a dose, a route and a schedule.

test_that(".parse_med_dose reads a strength out of an RxNorm drug name", {
  parse <- pcornet.synthetic:::.parse_med_dose

  r <- parse(c("lisinopril 10 MG Oral Tablet",
               "cefazolin 2000 MG Injection",
               "24 HR Metformin hydrochloride 500 MG Extended Release Oral Tablet"))
  expect_equal(r$dose, c(10, 2000, 500))
  expect_equal(r$unit, c("mg", "mg", "mg"))
})

test_that(".parse_med_dose takes the volume of a volume-prefixed injectable", {
  parse <- pcornet.synthetic:::.parse_med_dose

  # "10 ML ... 10 MG/ML" is ten millilitres given, not ten milligrams.
  r <- parse("10 ML Furosemide 10 MG/ML Injection")
  expect_equal(r$dose, 10)
  expect_equal(r$unit, "mL")
})

test_that(".parse_med_dose refuses a concentration as a dose", {
  parse <- pcornet.synthetic:::.parse_med_dose

  # A ratio states how strong the product is, never how much was given.
  r <- parse(c("albuterol 0.83 MG/ML Inhalation Solution",
               "sodium fluoride 0.0272 MG/MG Oral Gel",
               "72 HR Fentanyl 0.025 MG/HR Transdermal System"))
  expect_true(all(is.na(r$dose)))
  expect_true(all(is.na(r$unit)))
})

test_that(".parse_med_dose drops a strength an int column cannot hold", {
  parse <- pcornet.synthetic:::.parse_med_dose

  # MEDADMIN_DOSE_ADMIN is an int, so 0.075 would land as 0 and read as
  # "nothing was given". No dose is the truer answer.
  r <- parse("Levothyroxine Sodium 0.075 MG Oral Tablet")
  expect_true(is.na(r$dose))
  expect_true(is.na(r$unit))
})

test_that(".parse_med_dose returns units from the PCORnet valueset", {
  parse <- pcornet.synthetic:::.parse_med_dose

  r <- parse(c("lisinopril 10 MG Oral Tablet",
               "1 ML heparin sodium  porcine 5000 UNT/ML Injection"))
  expect_true(all(r$unit %in% c("mg", "mL", "ug", "U", "meq", "g")))
})

test_that(".parse_med_route maps dose form to a PCORnet route", {
  route <- pcornet.synthetic:::.parse_med_route

  expect_equal(route("lisinopril 10 MG Oral Tablet"), "ORAL")
  expect_equal(route("sodium fluoride 0.0272 MG/MG Oral Gel"), "ORAL")
  expect_equal(route("tropicamide 5 MG/ML Ophthalmic Solution"), "OPHTHALMIC")
  expect_equal(route("Fluticasone 50 MCG Nasal Spray"), "NASAL")
  expect_equal(route("albuterol 0.83 MG/ML Inhalation Solution"), "RESPIRATORY_TRACT")
  expect_equal(route("72 HR Fentanyl 0.025 MG/HR Transdermal System"), "TRANSDERMAL")
})

test_that(".parse_med_route sends injectables subcutaneous only when the agent is", {
  route <- pcornet.synthetic:::.parse_med_route

  # RxNorm says "Injection" without saying where, so the agents given
  # subcutaneously in practice are matched by name and the rest go IV.
  expect_equal(route("1 ML heparin sodium  porcine 5000 UNT/ML Injection"), "SUBCUTANEOUS")
  expect_equal(route("1 ML Epoetin Alfa 4000 UNT/ML Injection [Epogen]"), "SUBCUTANEOUS")
  expect_equal(route("cefazolin 2000 MG Injection"), "INTRAVENOUS")
  expect_equal(route("Cisplatin 50 MG Injection"), "INTRAVENOUS")
  expect_equal(route("NDA020800 0.3 ML Epinephrine 1 MG/ML Auto-Injector"), "INTRAMUSCULAR")
})

test_that(".med_admin_schedule holds one schedule per drug", {
  sched <- pcornet.synthetic:::.med_admin_schedule

  a <- sched("314076", "ORAL", "lisinopril 10 MG Oral Tablet")
  b <- sched("314076", "ORAL", "lisinopril 10 MG Oral Tablet")
  expect_equal(a$interval, b$interval)
})

test_that(".med_admin_schedule caps a parenteral course below an oral one", {
  sched <- pcornet.synthetic:::.med_admin_schedule

  oral <- sched("314076", "ORAL", "lisinopril 10 MG Oral Tablet")
  iv   <- sched("1665060", "INTRAVENOUS", "cefazolin 2000 MG Injection")
  expect_gt(oral$max_doses, iv$max_doses)
})

test_that(".med_admin_schedule gives cycle chemotherapy a single dose", {
  sched <- pcornet.synthetic:::.med_admin_schedule

  # Without this the fallback that spreads an undated order over the whole
  # stay would put a patient on twice-daily cisplatin for three weeks.
  chemo <- sched(c("1736854", "583214", "1734340"),
                 rep("INTRAVENOUS", 3),
                 c("Cisplatin 50 MG Injection", "Paclitaxel 100 MG Injection",
                   "etoposide 100 MG Injection [Etopophos]"))
  expect_equal(chemo$max_doses, rep(1L, 3))
})

test_that(".med_admin_schedule tolerates a missing route", {
  sched <- pcornet.synthetic:::.med_admin_schedule

  r <- sched("12345", NA_character_, "doxycycline hyclate 100 MG")
  expect_false(is.na(r$interval))
  expect_false(is.na(r$max_doses))
})

test_that("MED_ADMIN is loadable by name", {
  expect_true("MED_ADMIN" %in% pcornet.synthetic::SYNTHEA_LOADABLE_TABLES)
})
