test_that("CITATION has an entry for the package and one for the paper", {
  skip_on_cran()
  skip_if(!nzchar(system.file("CITATION", package = "modelbased")))
  cit <- utils::readCitationFile(
    system.file("CITATION", package = "modelbased"),
    meta = utils::packageDescription("modelbased")
  )
  expect_length(cit, 2L)
  expect_true(any(grepl("joss", unlist(cit$doi), ignore.case = TRUE)))
})
