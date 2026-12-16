#Test that rcatfish_collections returns proper collection information.


test_that("Test that rcatfish_collections returns proper collection information",{
  skip_on_cran()
  GetCollection <-try(rcatfish_collections(query = NULL, abbreviation = "UMMZ", country = NULL, sleep.time = 1.9))
  if ("try-error"%in%class(GetCollection)) {
    skip("could not connect to remote database")
  }else{
    expect_equal(unlist(GetCollection$Name), "University of Michigan Museum of Zoology, Ann Arbor, Michigan, U.S.A.")
    expect_equal(unlist(GetCollection$Country), "U.S.A.")
  }
  GetCollection2 <-try(rcatfish_collections(query = "Fisheries", abbreviation = NULL, country = NULL, sleep.time = 2.5))
  if ("try-error"%in%class(GetCollection2)) {
    skip("could not connect to remote database")
  }else{
    expect_equal(GetCollection2$Code[1], "AFAQ")
    expect_equal(GetCollection2$WebPage[[1]], "http://www.qafca.org.au/")
  }
})
