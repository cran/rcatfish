#Test that rcatfish_search returns proper information


test_that("rcatfish_search returns proper information",{
  skip_on_cran()
  skip_if_offline()
  if((.Platform$OS.type == "windows") & (grepl(pattern = "\\(OpenSSL", curl::curl_version()$ssl_version) == TRUE)){
    expect_error(rcatfish_search(query = "Cichla", type = "Species"))
  }else{
    
    #FIX TEST ISSUES WITH DUCKDB WRITING TO USER. WILL FAIL CRAN
    withr::local_options(list(duckdb.shared_home = FALSE))
    
    query.hit <-try(rcatfish_search("valid as Abactochromis", "Species", taxon.history = TRUE, phrase = TRUE))
    if ("try-error"%in%class(query.hit)) {
      skip("could not connect to remote database")
    }else{
      expect_identical(as.numeric(query.hit$TaxonSummary$DescriptionYear), 1935)
      expect_identical(query.hit$TaxonHistory$Authority[1], "Trewavas [E.] 1935")
      expect_identical(query.hit$TaxonHistory$RefNo[1], "4451")
    }
    #test that messaging runs for resetting time and resolving misspelled names
    Spelling.hit <-try(rcatfish_search(query = "Cichlaa ocellaris", "Species", taxon.history = FALSE, phrase = TRUE, sleep.time = 1, resolve = TRUE))
    if ("try-error"%in%class(Spelling.hit)) {
      skip("could not connect to remote database")
    }else{
      FoundCichla <- grep("Cichla ocellaris", Spelling.hit$NominalTaxa)
      expect_identical(Spelling.hit$Holotype[FoundCichla], "ZMB 2839")
    }
    
    #Fail resolving a name that has not hits on GNVerifier for Species
    expect_warning(rcatfish_search(query = "Aabbcc", "Species", taxon.history = FALSE, phrase = TRUE, sleep.time = 2, resolve = TRUE))
    
    
    #test that messaging runs for common names
    common.hit <-try(rcatfish_search(query = "Convict Cichlid", "Species", taxon.history = TRUE, phrase = TRUE, sleep.time = 2.5, common.name = TRUE, language = "English", unavailable = TRUE))
    if ("try-error"%in%class(common.hit)) {
      skip("could not connect to remote database")
    }else{
      expect_identical(unique(common.hit$TaxonSummary$Query), "Amatitlania nigrofasciata")
      expect_identical(unique(common.hit$TaxonHistory$Query), "Amatitlania nigrofasciata")
    }
    
    common.hit <-try(rcatfish_search(query = "Convict Cichlid", "Species", taxon.history = FALSE, phrase = TRUE, sleep.time = 2.5, common.name = TRUE, language = "English", unavailable = TRUE))
    if ("try-error"%in%class(common.hit)) {
      skip("could not connect to remote database")
    }else{
      expect_identical(unique(common.hit$TaxonSummary$Query), "Amatitlania nigrofasciata")
    }
    
    #test Genera
    Genus.hit <-try(rcatfish_search(query = "Mazarunia", "Genus", taxon.history = TRUE, phrase = TRUE, sleep.time = 1.9, common.name = FALSE, language = "English", unavailable = TRUE))
    if ("try-error"%in%class(Genus.hit)) {
      skip("could not connect to remote database")
    }else{
      expect_identical(Genus.hit$TaxonSummary$Author, "Kullander [S. O.] 1990")
      expect_all_equal(Genus.hit$TaxonHistory$ResultCode, "1_1")
      expect_all_equal(Genus.hit$TaxonHistory$RecognizedNomenclature, "Mazarunia")
      
    }
    
    #Fail resolving a name that has not hits on GNVerifier for Genera
    expect_warning(rcatfish_search(query = "Aabbcc", "Genus", taxon.history = FALSE, phrase = TRUE, sleep.time = 2, resolve = TRUE))
    
    
    #Check Other Flags
    
    SalmonSp <- Genus.hit <-try(rcatfish_search(query = "Salmo", "Species", taxon.history = FALSE, phrase = TRUE, sleep.time = 2.5, common.name = FALSE, unavailable = TRUE))
    Abant <- SalmonSp[which(SalmonSp$CurrentNomenclature == "Salmo abanticus"),]
    expect_identical(Abant$TypeLocality, "Lake Abant, northern Anatolia, Asiatic Turkey")#check type loacl
    expect_identical(as.vector(is.na(Abant[,10:16])), c(FALSE, TRUE, TRUE, TRUE, TRUE, TRUE, TRUE))#Check type info
    expect_identical(Abant$Family, "Salmonidae")
    expect_identical(Abant$Subfamily, "Salmoninae")
    
    SalmonGen <- Genus.hit <-try(rcatfish_search(query = "Salmonidae", "Genus", taxon.history = FALSE, phrase = TRUE, sleep.time = 2.5, common.name = FALSE, unavailable = TRUE))
    Cisco <- grep("Cisco",SalmonGen$NominalTaxa)
    expect_identical(SalmonGen[Cisco,]$Gender, "Masc.")
    expect_identical(SalmonGen[Cisco,]$AsSubgenus, "subgenus of Leucichthys")
    expect_identical(unlist(SalmonGen[Cisco,]$TypeBy), "Type by original designation.")
    expect_identical(unlist(SalmonGen[Cisco,]$TypeSpecies), "Argyrosomus nigripinnis")
    
    Hybrid <-try(rcatfish_search(query = "Hybrid", "Species", taxon.history = TRUE, phrase = TRUE, sleep.time = 2.5, common.name = FALSE, unavailable = TRUE))
    expect_identical(Hybrid$TaxonSummary$Holotype[which(Hybrid$TaxonSummary$NominalTaxa == "Rhinichthys bowersi")], "USNM 61576")
    expect_contains(Hybrid$TaxonHistory$RecognizedNomenclature[which(Hybrid$TaxonHistory$NominalTaxa == "Rhinichthys bowersi")], c("Rhinichthys bowersi","Pararhinichthys bowersi","Nocomis micropogon x Rhinichthys cataractae"))
    
    ####CHECK VARIOUS ERRORS####
    #Fail when multiple types are selected
    expect_error(rcatfish_search(query = "Salmo", c("Species","Genus"), taxon.history = FALSE, phrase = TRUE, sleep.time = 2.5, common.name = FALSE, unavailable = TRUE))
    
    #Fail common names on Genus
    expect_error(rcatfish_search(query = "Salmon", "Genus", taxon.history = FALSE, phrase = TRUE, sleep.time = 2.5, common.name = TRUE, unavailable = TRUE))
    
    #Fail when a common name is not found
    expect_error(rcatfish_search(query = "Aabbcc", "Species", taxon.history = FALSE, phrase = TRUE, sleep.time = 2, resolve = FALSE, common.name = TRUE))
    
  }
  
})

test_that("Errors on Windows without OpenSSL",{
  skip_on_cran()
  skip_if_not(.Platform$OS.type == "windows", "Only runs on Windows")
  local_mocked_bindings(
    curl_version = function() list(ssl_version = "Schannel (OpenSSL/3.0.8)"),
    .package = "curl"
  )
  
  expect_error(rcatfish_search(query = "Mazarunia", "Species", taxon.history = TRUE, phrase = TRUE, sleep.time = 2.5, common.name = FALSE, language = "English", unavailable = TRUE))
  expect_error(rcatfish_search(query = "Mazarunia", "Genus", taxon.history = TRUE, phrase = TRUE, sleep.time = 2.5, common.name = FALSE, language = "English", unavailable = TRUE))

})
  