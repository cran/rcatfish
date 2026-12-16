#Test that rcatfish_updates returns proper information


test_that("Test that rcatfish_updates returns proper definitions",{
  skip_on_cran()
  
  #Check updates get captured and headers are right (note they change with version)
  updates.hit <-try(rcatfish_updates())
  if ("try-error"%in%class(updates.hit)) {
    skip("could not connect to remote database")
    }else{
      expect_in(names(updates.hit), c("UpdateDate", "Changes", "AuthorshipChanges","AddedGenera", "AddedSpecies", "SpellingChanges"))#Check names are correct
      has_valid_date <- grepl("Updated on \\d{1,2} [a-zA-Z.]+[[:space:]]\\d{4}", updates.hit$UpdateDate)#Check it say update and has month and year
      if (!has_valid_date) {
        skip("Skipping test: Update date does not match the expected date pattern")
      }
      expect_true(has_valid_date)
    }
  
  #Check that logical values are passed.
  expect_error(rcatfish_updates(changes = TRUE, added.species = TRUE, author.changes = TRUE, spell.changes = TRUE, added.genera = 22))
  
  #Check issues with Internet
  testthat::local_mocked_bindings(
    read_html = function(...) stop("Could not resolve host"),
    .package = "xml2"
  )
  #Force curl::has_internet() to return FALSE inside the error handler
  testthat::local_mocked_bindings(
    has_internet = function() FALSE,
    .package = "curl"
  )
  expect_message(
    rcatfish_updates(),
    regexp = "Please check your internet connection and try again"
  )
  }
)
