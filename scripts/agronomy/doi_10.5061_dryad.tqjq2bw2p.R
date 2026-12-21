# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
   
"Ensuring food security in small-scale farming requires improvement of productivity of food crops to ensure access of food in local communities. the objective of the sorghum-legume demonstration trial was to demonstrate the performance of proven Sustainable Agricultural Intensification (SAI) practices in terms of yield, soil quality and labour efficiency. A farmers-led field trails were conducted in Nachunyu and Mmumbu villages in Lindi district, Tanzania. The SAI technologies validated include:  

i) Treatment 1: Conventional tillage – farmers practice, consisting of hand hoe cultivation, residue were removed, no herbicides applied (hand hoe weeding) and continuous sorghum  
ii) Treatment 2: Conservation tillage dibble stick, retention of crop residues but no herbicide use (traditional weeding), and cropping system of continuous sorghum, applied fertilizers and no burning of residues; 
iii) Treatment 3: Conservation tillage using dibble stick, retention of crop residues, applied herbicide immediately after planting , but continuous sorghum, applied fertilizer (NPS) and no burning of residues; 
iv) Treatment 4: Conservation agriculture with legume-sorghum rotation, tillage dibble stick, retention of crop residues, apply herbicide roundup soon after planting followed by traditional hand hoe weeding when needed after crop germination, apply fertilizers (NPS), started with sorghum in  season one (1) 2017/18. 

Soil samples were collected before the trials and after the trials. Data collected includes grain yields and residue biomass."
  
issues <- "
	NPS 23-21-0+4S is a grade, not a kg/ha rate, so those nutrient rates were not assigned.
	Initial and post-trial soil CSVs are not joined because village/site crosswalks are ambiguous.
	High cowpea yields at Hamasa (4,804-7,950 kg/ha across blocks 1-3) are kept as reported; verify whether fresh pod weight was recorded.
"

notes <- "
	Farmers practice (1FP, treatment 1) assigned crop_rotation = \"sorghum\" (continuous sorghum per abstract).
	irrigated and yield_moisture are not reported in the dataset.
	Not processed: 2806_-_2868_Soil_data_LINDI-DRYAD_2018-19.csv, 1593-1599_initial_soil_data-LINDI_SOIL_DRYAD.csv, Lindi_TZ_YldLEGU_All2018.csv.
"

    uri <- "doi:10.5061/dryad.tqjq2bw2p"
   group <- "agronomy"
   ff  <- carobiner::get_data(uri, path, group)
   
   meta <- carobiner::get_metadata(uri, path, group, major=2, minor=NA,
      data_organization = "SUA", #"Sokoine University of Agriculture", 
      publication=NA, 
      project="InnovAfrica", 
      data_type= "experiment", 
      treatment_vars= "herbicide_used; crop_rotation; planting_method; land_prep_method; residue_prevcrop; residue_prevcrop_used", 
      response_vars = "yield", 
      carob_contributor= "Cedric Ngakou", 
      carob_effort = NA,
      carob_date="2025-05-30"
   )
   
   
   f2 <- ff[ basename(ff)=="Yield-Legume_Harvest_all_sites2019-2020.csv"]
   f4 <- ff[ basename(ff)=="sas_input_tile_sorghum-2017-18.xlsx"]
   
   ### processing yield 2018-2019
   r2 <- read.csv(f2)
   d2 <- data.frame(
      trial_id= "1",
      location= tolower(r2$site),
      crop= tolower(gsub("GNUT|Gnut", "groundnut", r2$Crop)),
      rep= as.integer(r2$block),
      treatment= r2$trt,
      yield= r2$Kgperha,
      planting_date= "2018",
      harvest_date= "2019",
      on_farm= TRUE
   )
   
   ### residues from prior crop 2017-2018
   r4 <- carobiner::read.excel(f4)
 
   herb_used <- grepl("Gly", r4$TRT)
   d4 <- data.frame(
      location= tolower(r4$site),
      treatment= r4$trtNo.,
      crop_rotation = ifelse(grepl("LeSor", r4$TRT), "legume;sorghum",
                      ifelse(grepl("SorLe", r4$TRT), "sorghum;legume",
                      ifelse(grepl("Sor|1FP", r4$TRT), "sorghum", NA))),
      intercrops= ifelse(grepl("3CA_GlySor", r4$TRT), "maize", NA),
      herbicide_used= herb_used,
      herbicide_product= ifelse(herb_used, "glyphosate", NA),
      rep= as.integer(r4$REP),
      residue_prevcrop= r4$`residueKg/ha`
   )  

   d <- merge(d2, d4, by=c("location", "treatment", "rep"))

 
   d$country <- "Tanzania"
   d$adm1 <- "Lindi"
   d$treatment <- c("farmers practice", "CvT-dibble stick","CvT-dibble stick-glyphosate intercrop", "CA-dibble stick-glyphosate sorghum-legume rotation", "CA-glyphosate legume-sorghum rotation")[d$treatment]

	d$residue_prevcrop_used <- ifelse(grepl("CvT", d$treatment), TRUE, FALSE)
	    
	d$planting_method <- ifelse(grepl("CA", d$treatment), "direct seeding", 
	                            ifelse(grepl("CvT", d$treatment), "dibbling", "manual"))
	d$land_prep_method <- ifelse(grepl("farmers practice", d$treatment), "conventional",
	                       ifelse(grepl("CvT", d$treatment), "minimum tillage", "none"))

   fp <- grepl("farmers practice", d$treatment)
   d$fertilizer_type <- ifelse(fp, "none", "NPS")
   d$N_fertilizer <- ifelse(fp, 0, NA_real_)
   d$P_fertilizer <- ifelse(fp, 0, NA_real_)
   d$K_fertilizer <- ifelse(fp, 0, NA_real_)
   d$S_fertilizer <- ifelse(fp, 0, NA_real_)

   d$trial_id <- d$location
   d$yield_part <- ifelse(d$crop == "groundnut", "pod",
                   ifelse(d$crop %in% c("cowpea", "pigeon pea", "common bean", "soybean", "mung bean", "lablab"), "seed", "grain"))
   d$on_farm <- TRUE
   d$is_survey <- FALSE
   
   geo  <- data.frame(
      location= c("hamasa", "hiari", "mkombozi"),
      latitude= c(-6.775, -6.330, -6.674),
      longitude= c(39.243, 39.532, 39.0445),
      geo_from_source= c(rep(FALSE, 3))
   ) 
   d <- merge(d, geo, by="location", all.x = TRUE)   

   carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}


