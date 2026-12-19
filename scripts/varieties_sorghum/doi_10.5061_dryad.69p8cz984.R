# R script for "carob"
# license: GPL (>=3)

## ISSUES
# Three Springsure plots had negative yield (-1250 kg/ha), set to NA.
#
## NEW VARIABLES
# flag_leaf_height: height from plant base to flag leaf, cm
#
## MISSING
# harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer

carob_script <- function(path) {
   
"Local adaptation and genotype by environment (G×E) interactions affect the expression of phenotypes in crop species. An investigation on the interplay between adaptation and G×E on sorghum heterosis phenotypes is lacking. To address this question, a set of 112 diverse grain sorghum hybrids and their 22 inbred parents of local and exotic origins, representing the primary female and male heterotic groups, were tested in five contrasting sorghum growing environments across two years in Queensland, Australia. Plant height, days to flowering, seed yield, grain weight, and grain number were measured and used in the estimation of heterosis. Mid parent heterosis for yield ranged from -25 to 217% and was highly influenced by grain number. In contrast to observations in maize the magnitude of heterosis for yield was not associated with site mean. Striking differences were observed in heterosis in hybrids from locally developed inbred parents compared with hybrids that were developed from exotic inbred parents developed in other countries. Heterosis in the latter combination was higher on average across all the test environments for the majority of traits. We hypothesise maladaptive phenotypic plasticity in the exotic parents contributed to the observed differences in heterosis estimates. These data confirm that heterosis estimates in sorghum must be obtained and interpreted in relevant genetic and environmental contexts. Breeders in developing countries with low sorghum hybrid seed uptake will find these insights useful when selecting hybrids for broader adaptation, improving efficiency of their breeding programs."
   
   uri <- "doi:10.5061/dryad.69p8cz984"
   group <- "varieties_sorghum"
   ff <- carobiner::get_data(uri, path, group)
   
   meta <- carobiner::get_metadata(uri, path, group, major=5, minor=NA,
        data_organization = "UQL; QDPI", # The University of Queensland
        publication="doi:10.1002/csc2.21160", 
        project=NA,
        design = "row-column",
        data_type= "experiment", 
        treatment_vars= "variety;variety_type", 
        response_vars = "yield;plant_height;flowering_days;seed_weight;stalk_lodging", 
        carob_contributor= "Cedric Ngakou", 
        carob_effort = NA,
        carob_date="2025-06-24",
        carob_completion=100,
        notes=NA
   )
   
   
   f <- ff[basename(ff) == "Otwani_et_al__raw_data_.xlsx"]
   sheets <- c("Hermitage", "Biloela", "Dalby", "DalbyBox", "Springsure") 
   d <- lapply(sheets, function(i){
      r <- carobiner::read.excel(f, sheet = i, fix_names = TRUE)
      names(r) <- gsub("REP", "Rep", names(r))
      names(r) <- gsub("DTF", "DFL", names(r))
      names(r) <- gsub("Plot.yield.Kg.Ha|Yield.Kg.ha", "Yield.kg.ha", names(r))
      names(r) <- gsub("^(FLAG|FLG.Height|flag|Flag|HGTflag)$", "FLAG", names(r))
      names(r) <- gsub("^(LGD|ldg|Ldg)$", "LDG", names(r))
      if(is.null(r$X1000.seed.weight)) r$X1000.seed.weight <- NA
      if(is.null(r$Rep)) r$Rep <- NA
      if(is.null(r$LDG)) r$LDG <- NA
      hyb <- tolower(trimws(r$Hybrid))
      data.frame(
         planting_date = as.character(r$Year),
         location = r$Site,
         rep = as.integer(r$Rep),
         block_id = as.character(r$Range),
         plot_id = paste0(r$Range, "_", r$Row),
         variety = r$Genotype,
         treatment = r$Genotype,
         variety_type = ifelse(hyb == "hybrid", "hybrid", ifelse(hyb %in% c("line", "sg line", "female tester"), "inbred", hyb)),
         variety_pedigree = ifelse(!is.na(r$Female) & !is.na(r$Male) & r$Female != r$Male, paste0(r$Female, "/", r$Male), NA),
         variety_traits = ifelse(hyb %in% c("check", "sg line", "female tester", "tall mutant"), hyb, NA),
         plant_height = r$HGT,
         flag_leaf_height = r$FLAG,
         flowering_days = r$DFL, 
         stalk_lodging = ifelse(is.na(r$LDG), NA, as.character(round(r$LDG, 2))),
         yield = r$Yield.kg.ha, 
         seed_weight = r$X1000.seed.weight,
         trial_id = paste0(r$Site, "_", r$Year)
      )
   })
   
   d <- do.call(rbind, d)
   
   ## longitude/latitude (Hermitage Research Facility, Warwick, Queensland)
   geo <- data.frame(
      location = c("Hermitage", "Biloela", "Dalby", "Dalby Box", "Springsure"),
      latitude = c(-28.209, -24.4022, -27.1795, -27.1732, -24.1154),
      longitude = c(152.103, 150.5121, 151.2585, 151.2661, 148.0852)
   )
   d <- merge(d, geo, by = "location", all.x = TRUE)
   
   d$row_spacing <- 75
   d$crop <- "sorghum"
   d$country <- "Australia"
   d$adm1 <- "Queensland"
   d$geo_from_source <- FALSE
   d$yield_part <- "grain"
   d$on_farm <- !(d$location %in% c("Hermitage", "Biloela"))
   d$is_survey <- FALSE

   ## negative yield values (-1250 kg/ha in Springsure) are erroneous
   d$yield[!is.na(d$yield) & d$yield < 0] <- NA

   carobiner::write_files(path, meta, d)
}


