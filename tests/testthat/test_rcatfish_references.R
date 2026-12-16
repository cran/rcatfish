#Test that rcatfish_references returns proper reference information


test_that("rcatfish_references returns proper information",{
  skip_on_cran()
  #Test keywords
  reference.hit <-try(rcatfish_references(query = c("Heroina","Mazarunia"), type = "keyword", sleep.time = 1.9))
  if ("try-error"%in%class(reference.hit)) {
    skip("could not connect to remote database")
    }else{
      expect_identical(as.numeric(reference.hit$RefNo[1]), 22574)
      expect_all_true(reference.hit$RefNo[reference.hit$Query=="Mazarunia"]%in%c(16010, 32205))
    }
  
  #Test Ref Numbers
  reference.hit2 <-try(rcatfish_references(query = "2541", type = "RefNo", sleep.time = 2.01))
  if ("try-error"%in%class(reference.hit2)) {
    skip("could not connect to remote database")
    }else{
      expect_identical(as.numeric(grep(pattern = "A review of the Sparidae and related families of perch-like fishes found in the waters of Japan", reference.hit2$Reference)), 1)
    }
  
  #Test warning messages for no results found
  expect_warning(try(rcatfish_references(query = "111111111111111111111111", type = "RefNo", sleep.time = 2.01)))
  
  #Test erroring for more than one type supplied.
  expect_error(rcatfish_references(query = "2541", type = c("RefNo","keyword"), sleep.time = 2.01))
  
  }
)
