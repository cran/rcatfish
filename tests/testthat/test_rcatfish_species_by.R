#Test that rcatfish_species_by returns proper information


test_that("Test that rcatfish_species_by returns proper information",{
  skip_on_cran()
  
  #Simple search for information
  species.hit <-try(rcatfish_species_by(c("Ceratodontiformes", "Coelacanthiformes", "Cichliformes","Myxini")))
  if ("try-error"%in%class(species.hit)) {
    skip("could not connect to remote database")
    }else{
      expect_identical(species.hit$Ceratodontiformes$Valid.Genera[1], 3)#Check names are correct
      expect_equal(species.hit$Coelacanthiformes$Valid.Species[1], 2)#Check equality
    }
  
  #####Check totals work#####
  Total.Hit <-try(rcatfish_species_by("Totals"))
  
  #Extract from summary on main page to make sure totals match
  Sys.sleep(2)
  url <- "https://researcharchive.calacademy.org/research/ichthyology/catalog/fishcatmain.asp"
  
  total_species <- read_html(url) %>%
    html_text2() %>%
    str_extract("(?<=We record )[0-9,]+") %>%
    str_remove_all(",") %>%
    as.numeric()
  expect_equal(total_species, Total.Hit$Totals$Valid.Species)
  
  #####Check Bad Supplied Taxa Returns No Results#####
  expect_warning(try(rcatfish_species_by(c("Vertebrata"))))
  
  }
)
