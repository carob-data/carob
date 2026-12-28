# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
  
"N2Africa is to contribute to increasing biological nitrogen fixation and productivity of grain legumes among African smallholder farmers which will contribute to enhancing soil fertility, improving household nutrition and increasing income levels of smallholder farmers. As a vision of success, N2Africa will build sustainable, long-term partnerships to enable African smallholder farmers to benefit from symbiotic N2-fixation by grain legumes through effective production technologies including inoculants and fertilizers adapted to local settings. A strong national expertise in grain legume production and N2-fixation research and development will be the legacy of the project. The project is implemented in five core countries (Ghana, Nigeria, Tanzania, Uganda and Ethiopia) and six other countries (DR Congo, Malawi, Rwanda, Mozambique, Kenya & Zimbabwe) as tier one countries."

issues <- "
	Yield units Bunches, Bags, and blank cannot be converted to kg/ha, so those yields are left NA.
	d_crop_production_use.csv reports farm-level production without crop area; dividing by total farm_size_ha underestimates minor-crop yields.
	Dataset is an impact survey (N2Africa impact survey - Kenya, 2013); mineral fertilizer rates are assumed from N2Africa protocol rather than measured per plot.
"

notes <- "
	IS_KEN148 had two NA-yield bean rows (Beans and Climbing beans) in e_changes_production_use_2.csv; deduplicated after mapping both to common bean.
	Missing: planting_date, harvest_date, and yield_moisture are not reported in the dataset.
	Not processed: c_land_holding_management_2.csv (field-level table with column-shifted entries), e_changes_legume_haulm_process.csv, and household nutrition/input tables.
	duplicate_in: 1324 records from Kenya are also in doi:10.7910/DVN/OTFXKE, a compilation that took 1262 records from this dataset.
"

  uri <- "doi:10.25502/s0ra-cz37"
  group <- "agronomy"
  ff <- carobiner::get_data(uri, path, group)
 
  meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
    publication= NA, 
    data_organization = "IITA;ICRAF;WUR",
    related_to = "overlaps:doi_10.7910_DVN_OTFXKE",
    carob_contributor="Cedric Ngakou",
    carob_effort = NA,
    carob_date="2023-08-20",
    data_type="experiment",
    project=NA,
	response_vars = "yield",
	treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;inoculated"
  )
  
  f <- ff[basename(ff) == "a_general_1.csv"] 
  f6 <- ff[basename(ff) == "c_land_holding_management.csv"]
  f7 <- ff[basename(ff) == "d_crop_production_use.csv"]
  f12 <- ff[basename(ff) == "e_changes_production_use_2.csv"]
  # read the dataset
  r <- read.csv(f)
  r6 <- read.csv(f6)
  r7 <- read.csv(f7)
  r12 <- read.csv(f12)
  
  
  ## process file(s)
  d <- r[, c("farm_id","country","sector_state","action_site","village","gps_latitude","gps_longitude","gps_latitude_dec","gps_longitude_dec")] 
  
  colnames(d) <- c("trial_id", "country","location","adm1","adm2","latitude1","longitude1","latitude2","longitude2")
  
  # fix long and lat
  i <- is.na(d$latitude1)
  d$latitude1[i] <- d$latitude2[i]
  
  i <- is.na(d$longitude1)
  d$longitude1[i] <- d$longitude2[i]
  d$longitude <- d$longitude1
  d$latitude <- d$latitude1
  
  d1 <- r6[, c("farm_id","farm_size_ha","inoculant_type","other_min_fert_type")] 
  
  colnames(d1) <- c("trial_id","farm_size","inoculation_type","fertilizer_type")
  
  d2 <- r7[, c("farm_id", "crop","total_production_farm","weight_unit")] 
  
  colnames(d2) <- c("trial_id", "crop","yield1","yield_unit")
  
  #merge d1 and d
  d2 <- merge(d1,d2,by="trial_id")
  
  # process 
  d3 <- r12[,c("farm_id","legume_area_now_ha","crop","yield_amount_now","yield_unit_now")]
  colnames(d3) <- c("trial_id","farm_size","crop","yield1","yield_unit")
  d3$inoculation_type <- NA
  d3$fertilizer_type <- NA
  # append d3 and d2
  d3 <- rbind(d3,d2)
  
  d3$yield <- NA
  i <- which((d3$yield_unit %in% c("Kg", "kg")) & d3$farm_size > 0)
  d3$yield[i] <- d3$yield1[i] / d3$farm_size[i]
  i <- which((d3$yield_unit %in% c("tonnes", "MT")) & d3$farm_size > 0)
  d3$yield[i] <- d3$yield1[i] * 1000 / d3$farm_size[i]
  i <- which(d3$yield_unit == "Kg/acre" & d3$farm_size > 0)
  d3$yield[i] <- d3$yield1[i] / 0.404686
  # merge d and d3
  d <- merge(d, d3, by="trial_id", all.y = TRUE)
  # MPK and NPK in inoculant_type are fertilizers mistakenly entered as inoculants
  ino <- trimws(d$inoculation_type)
  d$inoculated <- !is.na(ino) & ino != "" & !(ino %in% c("MPK", "NPK"))
  d <- d[, c("country", "trial_id", "location","adm1","adm2","longitude", "latitude","crop", "yield","fertilizer_type","inoculated")]
  # # EGB: These are not OM applications, but more like the residue management.
  # # In any case none of the values indicate it was integrated in the field. Therefore, removing.
  # #process
  # d4 <- r10[,c("farm_id","haulm_use_now")]
  # colnames(d4) <- c("trial_id","OM_type")
  # #merge d and d4
  # d <- merge(d,d4,by="trial_id",all.x = T)
  # Add columns
  
  d$on_farm <- TRUE
  d$is_survey <- FALSE
  d$irrigated <- FALSE
  # fertilizer apply is 10-23-23 in 125kg that mean 12.5-28.5-28.5 IN 100kg 
  # Sympal contain: 0-23-26 from protocol
  # DAP content: 18% of N  and 46% P205 
  # Fertilizer rates: SSP and DAP will be applied using a uniform rate of 50 kg per hectare;
  #Urea was applied at a rate of 60 kg N/ha in Kenya and Rwanda trials and we assume it was the same in others Trials
  # Amount of CAN fertilizer apply is unknown 
  #add fertilizer
  d$N_fertilizer <- 0
  d$P_fertilizer <- 0
  d$K_fertilizer <- 0
  # NPK 10-23-23 at 125 kg/ha -> elemental N, P, K
  d$N_fertilizer[d$fertilizer_type=="NPK"] <- 125 * 0.10
  d$P_fertilizer[d$fertilizer_type=="NPK"|d$fertilizer_type=="NPK, CAN"] <- 125 * 0.23 / 2.29
  d$K_fertilizer[d$fertilizer_type=="NPK"|d$fertilizer_type=="NPK, CAN"] <- 125 * 0.23 / 1.2051
  
  # Sympal (0-23-26) application rate not reported -> leave P and K as NA
  d$N_fertilizer[d$fertilizer_type=="Sympal(NPK)" |d$fertilizer_type=="Sympal"] <- 0
  d$P_fertilizer[d$fertilizer_type=="Sympal(NPK)" |d$fertilizer_type=="Sympal"] <- NA
  d$K_fertilizer[d$fertilizer_type=="Sympal(NPK)" |d$fertilizer_type=="Sympal"] <- NA
  
  d$N_fertilizer[d$fertilizer_type=="Urea"] <- 60 * 0.46
  d$N_fertilizer[d$fertilizer_type=="DAP"] <- 50 * 0.18
  d$P_fertilizer[d$fertilizer_type=="DAP"|d$fertilizer_type=="DAP, Urea" |d$fertilizer_type=="DAP, CAN"] <- 50 * 0.46 / 2.29
  # SSP (20% P2O5 = 8.74% P) at 50 kg/ha
  d$P_fertilizer[d$fertilizer_type=="SSP"] <- 50 * 0.0874
  d$N_fertilizer[d$fertilizer_type=="DAP, Urea"] <- 60*0.46 + 50*0.18 
  d$N_fertilizer[d$fertilizer_type=="NPK, CAN"] <- 125 * 0.10 
  d$N_fertilizer[d$fertilizer_type=="DAP, CAN" ] <- 50*0.18 
  d$N_fertilizer[d$fertilizer_type=="Urea, CAN" ] <- 60*0.46 
  #fix country name
  dd <- carobiner::fix_name(d$country,"title")
  d$country <- dd
  # fix crop name 
  p <- carobiner::fix_name(d$crop,"lower")
  p <- gsub("soybeans","soybean",p)
  p <- gsub("sweet potatoes","sweetpotato",p)
  p <- gsub("upland rice","rice",p)
  p <- gsub("soya","soyben",p)
  p <- gsub("soyebean","soybean",p)
  p <- gsub("soybeanbean","soybean",p)
  p <- gsub("fingermillet","finger millet",p)
  p <- gsub("soy","soybean",p)
  p <- gsub("potatoes","potato",p)
  p <- gsub("cow pea","cowpea",p)
  p <- gsub("beams","common bean",p)
  p <- gsub("vegetables","vegetable",p)
  p <- gsub("simsim","sesame",p)
  p <- gsub("green grams","mung bean",p)
  p <- gsub("greengrams","mung bean",p)
  p <- gsub("soybean beens","soybean",p)
  p <- gsub("soybeanbean","soybean",p)
  p <- gsub("groundnuts","groundnut",p)
  p <- gsub("bambaranut","bambara groundnut",p)
  p <- gsub("bananas","banana",p)
  p <- gsub("bush beans","common bean",p)
  p <- gsub("bush bean","common bean",p)
  p <- gsub("climbing beans","common bean",p)
  p <- gsub("climbing bean","common bean",p)
  p <- gsub("beans","common bean",p)
  p <- gsub("kales","kale",p)
  p <- gsub("roscoco","common bean",p)
  p <- gsub("soybeans","soybean",p)
  p <- gsub("soybeanben","soybean",p)
  d$crop <- p
  d$crop[d$crop=="bean"] <- "common bean"
  # Fix fertilizer_type
  p <- carobiner::fix_name(d$fertilizer_type)
  p <- gsub("DAP, CAN","DAP; CAN",p)
  p <- gsub("NPK, CAN","NPK; CAN",p)
  p <- gsub("DAP, Urea","DAP; urea" ,p)
  p <- gsub("Urea, CAN","urea; CAN" ,p)
  p <- gsub("Urea","urea",p)
  p <- gsub("Compost manure","unknown",p)
  d$fertilizer_type <- p
  d$fertilizer_type[d$fertilizer_type=="Sympal(NPK)"] <- "NPK"
  d$fertilizer_type[d$fertilizer_type=="Sympal"] <- "NPK"
  # fix long and lat coordinate
	geo <- data.frame(
		adm2=c("Ageti","Kadianga","Ojamii","Okuleu","Oyamu","Waanda","Bumagunda","Jemugongu","Kitumba","Manyatta","Mbale","Sio-Port", "Stella", "Abur-Rwatana","Apokor","Apokori","Katakua B'","Katakwa","Katelepai"),
        lat=c(0.3712048,-0.6627352,0.3712048,0.3712048,0.3712048,-0.1029109,0.3712048,-0.1029109,0.0819283,-0.374523,0.083501,0.2240966,-1.0211616,0.3712048,0.5299792,0.5299792,0.3712048,0.3712048,0.73333),
        lon=c(34.2647952,34.6114179,34.2647952,34.2647952,34.2647952,34.7541761,34.2647952,34.7541761,34.7084197,37.4491755,34.7203265,34.0216329,34.3096432,34.2647952,34.28206,34.28206,34.3096432,34.3096432,34.36667)
	)
  
  d <- merge(d, geo, by="adm2", all.x = TRUE)
  d$geo_from_source <- TRUE
  i <- !is.na(d$lat)
  d$latitude[i] <- d$lat[i]
  d$longitude[i] <- d$lon[i]
  d$geo_from_source[i] <- FALSE
  d$lat <- d$lon <- NULL
  #Fix error in lon and lat
  i <- d$adm1=="Kakamega"
  d$longitude[i] <- 34.75
  d$latitude[i] <- 0.2833
  d$geo_from_source[i] <- FALSE
  i <- d$adm1=="Kisumu"
  d$longitude[i] <- 34.7542
  d$latitude[i] <- -0.1029
  d$geo_from_source[i] <- FALSE
  i <- d$adm1=="Busia"
  d$longitude[i] <- 34.36667
  d$latitude[i] <- 0.73333
  d$geo_from_source[i] <- FALSE
  
  #fix crop yield limit by crop
  d$yield[d$crop=="common bean" & d$yield > 9000] <- NA
  d$yield[d$crop=="groundnut" & d$yield > 8500] <- NA
  d$yield[d$crop=="soybean" & d$yield > 15000] <- NA
  # fix whitespace in variable
  for (col in c("fertilizer_type", "location", "adm1", "adm2", "crop")) {
    d[[col]] <- trimws(as.character(d[[col]]))
    d[[col]][d[[col]] == ""] <- NA
  }
  d$yield_part <- "seed"
  d$yield_part[d$crop %in% c("maize", "sorghum", "millet", "finger millet", "rice")] <- "grain"
  d$yield_part[d$crop %in% c("cassava", "sweetpotato")] <- "roots"
  d$yield_part[d$crop == "potato"] <- "tubers"
  d$yield_part[d$crop == "banana"] <- "fruit"
  d$yield_part[d$crop %in% c("kale", "tobacco", "vegetable")] <- "leaves"
  d$yield_part[d$crop == "sugarcane"] <- "stems"
  d$yield_isfresh <- NA

  # IS_KEN148 has both "Beans" and "Climbing beans" with NA yield in r12
  d <- unique(d)

  # the records from Kenya are also in the compilation OTFXKE, that was partly made from Carob
  d$duplicate_in <- ifelse(d$country %in% "Kenya", "doi_10.7910_DVN_OTFXKE", NA)

  carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)
}
