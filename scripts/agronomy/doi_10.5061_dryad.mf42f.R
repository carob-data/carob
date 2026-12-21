# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# herbicide_product: monolinuron, tebutam, thifensulfuron, tralkoxydim, trietazine
# insecticide_product: pirimicarb
# fungicide_product: carbendazim, fenpropimorph, fluquinconazole, prochloraz, tridemorph

carob_script <- function(path) {
   
"
Grain legume crops are a significant component of the human diet and animal feed and have an important role in the environment, but the global diversity of agricultural legume species is currently underexploited. Experimental assessments of grain legume performances are required, to identify potential species with high yields. Here, we introduce a dataset including results of field experiments published in 173 articles. The selected experiments were carried out over five continents on 39 grain legume species. The dataset includes measurements of grain yield, aerial biomass, crop nitrogen content, residual soil nitrogen content and water use. When available, yields for cereals and oilseeds grown after grain legumes in the crop sequence are also included. The dataset is arranged into a relational database with nine structured tables and 198 standardized attributes. Tillage, fertilization, pest and irrigation management are systematically recorded for each of the 8,581 crop*field site*growing season*treatment combinations. The dataset is freely reusable and easy to update. We anticipate that it will provide valuable information for assessing grain legume production worldwide.
"

issues <- "
	Six impossible grain_N values (>100 mg/g, up to 1408 mg/g from tiny grain yields vs high grain N uptake) set to NA.
	48 lentil rows with Tillage_Seeding_Density = 100-400 labeled g.m-2 (1000-4000 kg/ha, likely seeds.m-2) set to NA for seed_rate.
	High soil_N_total at Minkoameyos (2.25% N vs 0.21% C) is likely a raw 10x typo; kept as reported.
	Verify non-standard pesticide product name mappings in Weed_Insect_Fungi.csv.
"

notes <- "
	Crop.csv is merged with Crop_Sequence_Trt.csv on IDRotation (all 8,581 crop rows retained); Weed_Insect_Fungi.csv is aggregated per IDCrop_Crop to avoid duplicating yield rows.
	grain_protein standardized to % from Percentage, g/kg, mg/g, kg/ha, and t/ha (0 on crop failure rows set to NA).
	Tillage_Seeding_Density split by unit into seed_density (seeds/ha) and seed_rate (kg/ha); irrigation_amount converted from m3/ha to mm (/10).
	Chemical doses converted from g/ha to kg/ha (/1000); volume, concentration, and seed-treatment dose units set to NA for *_amount.
	High N (1300), P (455), and K (318.5 kg/ha) are genuine NifTAL +N control treatments on Maui, Hawaii.
	Ten sites with erroneous raw coordinates (including Hojbakkegard, Denmark) were assigned approximate coordinates (geo_from_source = FALSE).
"

   uri <- "doi:10.5061/dryad.mf42f"
   group <- "agronomy"
   ff <- carobiner::get_data(uri, path, group)
   
   meta <- carobiner::get_metadata(uri, path, group, major=1, minor=NA,
      data_organization = "UPS", #Université Paris-Saclay 
      publication="doi:10.1038/sdata.2016.84", 
      project=NA, 
      data_type= "compilation", 
      treatment_vars= "N_fertilizer; P_fertilizer; K_fertilizer; land_prep_method; variety", 
      response_vars = "yield", 
      carob_contributor= "Cedric Ngakou", 
      carob_effort = NA,
      carob_date="2025-06-28",
      carob_completion=100
   )
   
   
   f1 <- ff[basename(ff) == "Crop_Sequence_Trt.csv"]
   f2 <- ff[basename(ff) == "Crop.csv"]
   f3 <- ff[basename(ff) == "Fertilization.csv"]
   f4 <- ff[basename(ff) == "Irrigation.csv"]
   f5 <- ff[basename(ff) == "Site.csv"]
   f6 <- ff[basename(ff) == "Tillage.csv"]
   f7 <- ff[basename(ff) == "Weed_Insect_Fungi.csv"]
   
   
   ### Process Crop_Sequence_Trt.csv file 
   
   r1<- read.csv(f1)
   
   d1 <- data.frame(
      IDRotation= r1$IDRotation,
      species_order= tolower(r1$Crop_Sequence_Trt_Species_Order),
      cultivar_seq= ifelse(grepl("Alexia|Express|Makwa|Rosetown", r1$Crop_Sequence_Trt_Cultivar_Name), NA, r1$Crop_Sequence_Trt_Cultivar_Name),
      #season= as.character(r1$Crop_Sequence_Trt_Growing_Season_Number),
      site_id= r1$IDSite_Site
   )
   
   
   ### Process crop file 
   
   r2 <- read.csv(f2)

   # Standardize grain_protein to % using Crop_Protein_Quantity_Percentage_Grain_Unit
   gp_raw <- r2$Crop_Protein_Quantity_Percentage_Grain
   gp_u <- r2$Crop_Protein_Quantity_Percentage_Grain_Unit
   gp_pct <- ifelse(gp_u == "Percentage", gp_raw,
      ifelse(gp_u %in% c("g.kg-1", "mg.g-1"), gp_raw / 10,
      ifelse(gp_u == "kg.ha-1" & !is.na(r2$Crop_Yield_Grain) & r2$Crop_Yield_Grain > 0, gp_raw / (r2$Crop_Yield_Grain * 10),
      ifelse(gp_u == "t.ha-1" & !is.na(r2$Crop_Yield_Grain) & r2$Crop_Yield_Grain > 0, gp_raw / r2$Crop_Yield_Grain * 100, NA_real_))))
   gp_pct[!is.na(gp_pct) & gp_pct == 0] <- NA_real_

   # Crop_N_Quantity_Grain is N uptake (kg/ha); divide by yield (t/ha) for concentration (mg/g)
   gn <- ifelse(!is.na(r2$Crop_Yield_Grain) & r2$Crop_Yield_Grain > 0, r2$Crop_N_Quantity_Grain / r2$Crop_Yield_Grain, NA_real_)
   # 6 rows with impossible >100 mg/g (140-1408 mg/g) from tiny grain yields vs high grain N uptake
   gn[!is.na(gn) & gn > 100] <- NA_real_
   
   d2 <- data.frame(
      IDRotation= r2$IDRotation_CropSystem,
      IDCrop_Crop= r2$IDCrop,
      treatment= trimws(r2$Crop_Sequence_Treatment_Name),
      crop= tolower(r2$Crop_Species_Common_Name),
      planting_date= substr(gsub("NA |\\.", "", r2$Crop_Date_Seeding), 1, 11),
      harvest_date= substr(gsub("NA |\\.", "", r2$Crop_Date_Harvest), 1, 11),
      #harvest_days= as.numeric(gsub(" or 212| or 222| or 165", "", r2$Crop_Date_From_Seeding_To_Harvest_Day_Number)),
      rep= as.integer(r2$Crop_Replicate_Number),
      yield= r2$Crop_Yield_Grain * 1000, # t/ha -> kg/ha
      yield_moisture= (1 - r2$Crop_Yield_Grain_DM_Percentage) * 100, # DM fraction -> moisture %
      y_total= r2$Crop_Biomass_Aerial * 1000, # t/ha -> kg/ha
      harvest_index= r2$Crop_Harvest_Index * 100, # fraction -> %
      grain_N= gn,
      grain_protein= gp_pct,
      on_farm= NA,
      is_survey= FALSE,
      yield_part= "grain"
   )
   
   ### Fixing harvest and planting date
   
   ## Planting date
   d2$planting_date <-  gsub(" ", "-", carobiner::eng_months_to_nr(d2$planting_date))
   d2$planting_date <- sub("^(\\d{1})-(\\d{4})$", "0\\1-\\2",  d2$planting_date)
   d2$planting_date <- sub("^(\\d{2})-(\\d{1})-(\\d{4})$", "\\1-0\\2-\\3", d2$planting_date)
   d2$planting_date <- gsub("\\(between-ra|na-na-na|na-na|\\(rainy-seas|\\(after-rain|\\(autumn\\)-19|\\(spring\\)-19|\\(summer\\)-19|5-6-200|3-4-200|\\(winter\\)-19", NA, d2$planting_date)
   d2$planting_date <- gsub("-ma|-fe|-ja|-oc", "", d2$planting_date)
   d2$planting_date <- gsub("avr", "03", d2$planting_date)
   ### fixing date format (DD-MM-YY to YY-MM-DD and MM-YY to YY-MM)
   d2$planting_date <- ifelse( grepl("^\\d{2}-\\d{4}$", d2$planting_date), sub("^(\\d{2})-(\\d{4})$", "\\2-\\1", d2$planting_date),       
      ifelse( grepl("^\\d{2}-\\d{2}-\\d{4}$", d2$planting_date), sub("^(\\d{2})-(\\d{2})-(\\d{4})$", "\\3-\\2-\\1", d2$planting_date), NA))
   d2$planting_date <- gsub("1979-1980|1987-1988-1|1994-1995-1|1992-1993-1|3-2003|11-12-199|1983-1984|1986-11-31|1987-11-31"  , NA , d2$planting_date)
   
   # harvest date 
   d2$harvest_date <-  gsub(" ", "-", carobiner::eng_months_to_nr(d2$harvest_date))
   d2$harvest_date <- gsub("\\(between-ra|na-na-na|na-na|\\(rainy-seas|\\(after-rain|\\(autumn\\)-19|\\(spring\\)-19|\\(summer\\)-19|5-6-200|\\(winter\\)-19|1986-1987-1", NA, d2$harvest_date)
   d2$harvest_date <- gsub("-ma|-fe|-ja|-oc", "", d2$harvest_date)
   d2$harvest_date <- sub("^(\\d{1})-(\\d{4})$", "0\\1-\\2",  d2$harvest_date)
   d2$harvest_date <- sub("^(\\d{2})-(\\d{1})-(\\d{4})$", "\\1-0\\2-\\3", d2$harvest_date)
   
   d2$harvest_date <- ifelse( grepl("^\\d{2}-\\d{4}$", d2$harvest_date), sub("^(\\d{2})-(\\d{4})$", "\\2-\\1", d2$harvest_date),       
                     ifelse( grepl("^\\d{2}-\\d{2}-\\d{4}$", d2$harvest_date), sub("^(\\d{2})-(\\d{2})-(\\d{4})$", "\\3-\\2-\\1", d2$harvest_date), NA))
   d2$harvest_date <- gsub("2008-2009-2|1996-or-199|8-9-200|1984-1985-1|1992-1993-1|1997-1998-1|2000-24-7|2000-14-8|11-12-200|1996-1997-1|1994-1995-1|1993-1994-1|1985-1986|1986-1987|9-10-200|1983-1984|1991-1992|1995-1996-1|1999-2000|1-2-199|5-6-199|1987-1988-1|1998-11-31", NA, d2$harvest_date)
   ### removing harvest date less than 45 days from planting date (harvest day for crop related is more than 90 days after planting so it's probably an mistake)
   d2$harvest_date <- ifelse(grepl("2007-08-06|1989-02-28|1989-02-10|1989-01-26|1989-02-09", d2$harvest_date), NA, d2$harvest_date)
   
   #### Merge d2 and d1 on IDRotation (1-to-1 with site_id)
   d <- merge(d2, d1, by="IDRotation", all.x = TRUE)
   # Extract crop-specific cultivar from single-crop or hyphen-separated rotation sequence
   extract_variety <- function(crop, sp_ord, cv_seq) {
      if (is.na(cv_seq) || !nzchar(trimws(cv_seq))) return(NA_character_)
      if (!grepl("-", sp_ord, fixed = TRUE)) {
         return(if (crop == sp_ord) gsub(" ", "", cv_seq) else NA_character_)
      }
      sps <- trimws(strsplit(sp_ord, "-", fixed = TRUE)[[1]])
      cvs <- trimws(strsplit(cv_seq, "-", fixed = TRUE)[[1]])
      if (length(sps) == length(cvs)) {
         idx <- match(crop, sps)
         if (!is.na(idx) && nzchar(cvs[idx]) && cvs[idx] != "NA") return(gsub(" ", "", cvs[idx]))
      }
      NA_character_
   }
   d$variety <- mapply(extract_variety, d$crop, d$species_order, d$cultivar_seq, USE.NAMES = FALSE)
   d$species_order <- d$cultivar_seq <- NULL
   
   ### Process fertilizer file 
   
   r3 <- read.csv(f3)
   names(r3) <- gsub("Fertilization_NPK_Dose_Product_Name", "fertilizer_type",  names(r3))
   r3$fertilizer_type <- ifelse(grepl("Fertilzer formula|Fertilizer formula", r3$fertilizer_type), "NPK",
         ifelse(grepl("Monoammonium phosphate", r3$fertilizer_type), "MAP",
         ifelse(grepl("Potassium chloride|Potassium", r3$fertilizer_type), "KCl",
         ifelse(grepl("Single super phosphate|Super phosphate", r3$fertilizer_type), "SSP",
         ifelse(grepl("Double super phosphate", r3$fertilizer_type), "DSP",
         ifelse(grepl("Potassium muriate", r3$fertilizer_type), "MOP",
         ifelse(grepl("Ammonium nitrate", r3$fertilizer_type), "AN",
         ifelse(grepl("Triple super phosphate", r3$fertilizer_type), "TSP",
         ifelse(grepl("Diammonium phosphate", r3$fertilizer_type), "DAP",
         ifelse(grepl("Calcium ammonium nitrate", r3$fertilizer_type), "CAN", r3$fertilizer_type))))))))))
   
   
   P <- carobiner::fix_name(r3$fertilizer_type)
   P <- gsub("Urea \\(46.00\\%N)|Urea|Urea \\(46.40\\%N)|NULL or Urea|urea \\(46.00\\%N)|urea \\(46.40\\%N)", "urea", P) 
   P <- gsub("Potassium nitrate","KNO", P)
   P <- gsub("Potassium sulphate","SOP", P)
   P <- gsub("Urea and Ammonium sulphate","urea; DAS", P)
   P <- gsub("Ammonium sulphate","DAS", P)
   P <- gsub("K2O|P2O5","NPK", P)
   P <- gsub("Anhydrous ammonia","unknown", P)
   P <- gsub("urea and DAS|DAS and urea","urea; DAS", P)
   P <- gsub("NULL","none", P)
   P <- gsub("NA and Manure \\(1.80\\%N)","none", P)
   r3$fertilizer_type <- P
   
   
   parse_formula_pct <- function(ut, idx) {
      m <- regmatches(ut, regexec("\\(([0-9.NA]+)-([0-9.NA]+)-([0-9.NA]+)\\)", ut))
      sapply(m, function(x) if (length(x) >= idx + 1) suppressWarnings(as.numeric(x[idx + 1])) else NA_real_)
   }

   N_fert <- r3[grepl("N", r3$Fertilization_NPK), ]
   names(N_fert) <- gsub("^Fertilization_NPK_Dose$", "N_fertilizer", names(N_fert))
   names(N_fert) <- gsub("fertilizer_type", "fertilizer_type1", names(N_fert))
   N_fert <- N_fert[, c("N_fertilizer", "fertilizer_type1", "Fertilization_NPK_Dose_Unit_Type", "IDCrop_Crop")]
   N_fert$N_fertilizer <- gsub(" and 3000.00|NA and 10.00| and 10.00| and 35.00| and 28.00| and 59.00| and 60.00| or 7.00 or 15.00 or 22.00 or 29.00 or 44.00 and 20.00| or 50.00| or 40.00 or 80.00| or 60.00", NA, N_fert$N_fertilizer)
   n_val <- as.numeric(N_fert$N_fertilizer)
   ut <- N_fert$Fertilization_NPK_Dose_Unit_Type
   n_fpct <- parse_formula_pct(ut, 1)
   N_fert$N_fertilizer <- ifelse(ut == "N", n_val,
      ifelse(ut %in% c("Urea", "Urea (46.00%N)"), n_val * 0.46,
      ifelse(ut == "Ammonium nitrate", n_val * 0.34,
      ifelse(ut == "Ammonium sulphate", n_val * 0.21,
      ifelse(ut == "Diammonium phosphate", n_val * 0.18,
      ifelse(grepl("Fertilizer formula", ut), n_val * n_fpct / 100, NA))))))
   N_fert$Fertilization_NPK_Dose_Unit_Type <- NULL

   P_fert <- r3[grepl("P", r3$Fertilization_NPK), ]
   names(P_fert) <- gsub("^Fertilization_NPK_Dose$", "P_fertilizer", names(P_fert))
   names(P_fert) <- gsub("fertilizer_type", "fertilizer_type2", names(P_fert))
   P_fert <- unique(P_fert[, c("P_fertilizer", "fertilizer_type2", "Fertilization_NPK_Dose_Unit_Type", "IDCrop_Crop")])
   P_fert$P_fertilizer <- gsub(" and 3000.00| or 30.00 or 90.00| or 30.00 or 60.00| or 17.80| or 7.00 or 15.00 or 22.00 or 29.00 or 44.00", NA, P_fert$P_fertilizer)
   p_val <- as.numeric(P_fert$P_fertilizer)
   ut <- P_fert$Fertilization_NPK_Dose_Unit_Type
   p_fpct <- parse_formula_pct(ut, 2)
   p_is_oxide <- grepl("NA-NA-NA", ut)
   P_fert$P_fertilizer <- ifelse(ut == "P", p_val,
      ifelse(ut %in% c("P2O5", "P2O"), p_val / 2.29,
      ifelse(ut == "Diammonium phosphate", p_val * 0.201,
      ifelse(ut == "Triple super phosphate", p_val * 0.201,
      ifelse(ut %in% c("Double super phosphate", "Double super phosphate (17.50%P)"), p_val * 0.175,
      ifelse(ut == "Single super phosphate (9.10%P)", p_val * 0.091,
      ifelse(ut == "Single super phosphate (9.60%P)", p_val * 0.096,
      ifelse(ut %in% c("Single super phosphate", "Super phosphate"), p_val * 0.0874,
      ifelse(grepl("Fertilizer formula", ut), p_val * p_fpct / 100 / ifelse(p_is_oxide, 2.29, 1), NA)))))))))
   P_fert$Fertilization_NPK_Dose_Unit_Type <- NULL

   K_fert <- r3[grepl("K", r3$Fertilization_NPK), ]
   names(K_fert) <- gsub("^Fertilization_NPK_Dose$", "K_fertilizer", names(K_fert))
   names(K_fert) <- gsub("fertilizer_type", "fertilizer_type3", names(K_fert))
   K_fert <- unique(K_fert[, c("K_fertilizer", "fertilizer_type3", "Fertilization_NPK_Dose_Unit_Type", "IDCrop_Crop")])
   K_fert$K_fertilizer <- gsub(" and 3000.00", NA, K_fert$K_fertilizer)
   k_val <- as.numeric(K_fert$K_fertilizer)
   ut <- K_fert$Fertilization_NPK_Dose_Unit_Type
   k_fpct <- parse_formula_pct(ut, 3)
   k_is_oxide <- grepl("NA-NA-NA", ut)
   K_fert$K_fertilizer <- ifelse(ut == "K", k_val,
      ifelse(ut == "K2O", k_val / 1.2051,
      ifelse(ut == "Potassium chloride", k_val * 0.50,
      ifelse(ut == "Potassium chloride (24.90%K)", k_val * 0.249,
      ifelse(ut == "Potassium muriate (49.50%K)", k_val * 0.495,
      ifelse(ut == "Potassium sulphate", k_val * 0.42,
      ifelse(grepl("Fertilizer formula", ut), k_val * k_fpct / 100 / ifelse(k_is_oxide, 1.2051, 1), NA)))))))
   K_fert$Fertilization_NPK_Dose_Unit_Type <- NULL

   
   #### merge N_fert, P_fert, K_fert data 
   
   d3 <- merge(P_fert, K_fert, by="IDCrop_Crop", all= TRUE)
   
   d3 <- merge(N_fert, d3, by="IDCrop_Crop", all= TRUE)
   
   d3$fertilizer_type <- gsub("; NA|; none; none|; NA; NA|none; |NA; |; none", "", paste(d3$fertilizer_type1, d3$fertilizer_type2, d3$fertilizer_type3, sep = "; "))
   
   d3$fertilizer_type1 <- d3$fertilizer_type2 <- d3$fertilizer_type3 <- NULL
   d3$fertilizer_type[grepl("NA", d3$fertilizer_type)] <- "none"
   
   ### merge d3 and d 
   
   d <- merge(d, d3, by= "IDCrop_Crop", all.x = TRUE)
   
   
   
   ### Process Irrigation file 
   
   r4 <- read.csv(f4)
   ir_raw <- as.numeric(gsub(" or NA", "", r4$Irrigation_Presence_Irrigation_Dose))
   ir_u <- r4$Irrigation_Presence_Irrigation_Dose_Unit
   # Convert m3/ha to mm (/10); L/m2 equals mm
   ir_mm <- ifelse(ir_u == "m3.ha-1", ir_raw / 10, ir_raw)
   
   d4 <- unique(data.frame(
      irrigation_amount= ir_mm,
      irrigation_method= r4$Irrigation_Presence_Irrigation_Method,
      IDCrop_Crop= r4$IDCrop_Crop,
      irrigated= ifelse(grepl("1", r4$Irrigation_Presence_Irrigation), TRUE, FALSE)
   ))  
   
   P <- carobiner::fix_name(d4$irrigation_method)
   P <- gsub("Alternate furrow|Conventional furrow|Furrow","furrow", P)
   P <- gsub("Canal or Tube","unknown", P)
   P <- gsub("Drip","drip", P)
   P <- gsub("Flood","flood", P)
   P <- gsub("NULL|NULL or Gradient level 1 or Gradient level 2 or Fully irrigated","none", P)
   P <- gsub("Sprinkler","sprinkler", P)
   P <- gsub("T tape","unknown", P)
   P <- gsub("Watering can","unknown", P)
   d4$irrigation_method <- P
   ### merge d and d4
   d <- merge(d, d4, by="IDCrop_Crop", all.x = TRUE) 
   
   ### Process Site file 
   
   r5 <- read.csv(f5, header = TRUE, skipNul = TRUE)
  
   d5 <- data.frame(
      site_id= r5$IDSite,
      location= r5$Site_Name,
      country= r5$Site_Country,
      adm1= r5$Site_City_State_Region,
      latitude= r5$Site_Latitude,
      longitude= r5$Site_Longitude,
      geo_from_source= TRUE,
      #soil depths are doubtful. More likely soil sampling depths in most cases
	  #soil_depth = r5$Site_Soil_Depth_Variable_m
      #r5$Site_Soil_Classification_Name,
      soil_type= r5$Site_Soil_Texture_Name,
      soil_sand= r5$Site_Soil_Sand_Percentage,
      soil_silt= r5$Site_Soil_Silt_Percentage,
      soil_clay= r5$Site_Soil_Clay_Percentage,
      soil_pH = ifelse(grepl("H2O", r5$Site_Soil_pH_Basis), r5$Site_Soil_pH, NA),
      soil_pH_CaCl2= ifelse(grepl("CaCl2|Ca", r5$Site_Soil_pH_Basis), r5$Site_Soil_pH, NA),
      soil_pH_KCl= ifelse(grepl("KCl", r5$Site_Soil_pH_Basis), r5$Site_Soil_pH, NA),
      soil_SOM= r5$Site_Soil_Organic_Matter_Percentage,
      soil_N_total= as.numeric(gsub(" \\(only to 0.10 m depth\\)", "", r5$Site_Soil_N_Percentage)) * 10000, # % -> mg/kg
      soil_C_total= as.numeric(gsub(" \\(only to 0.10 m depth\\)", "", r5$Site_Soil_C_Percentage)),
      rain= r5$Site_Precipitation_mm,
      #season= r5$Site_Precipitation_Period,
      year= gsub("from ", "",  r5$Site_Precipitation_Period_Year),
      month= r5$Site_Temperature_Period_Month,
      temp= r5$Site_Temperature_Celsius
   )
   
   i <- grepl("Canada", d5$country) & grepl("Indian Head", d5$location) 
   d5$longitude[i] <- -103.669
   d5$latitude[i] <- 50.533
   d5$geo_from_source[i] <- FALSE
   
   i <- grepl("Canada", d5$country) & grepl("Saint Johns", d5$location) 
   d5$longitude[i] <- -52.7531
   d5$latitude[i] <- 47.5562
   d5$geo_from_source[i] <- FALSE
   
   i <- grepl("Italy", d5$country) & grepl("Pietranera", d5$location) 
   d5$longitude[i] <- 9.3049
   d5$latitude[i] <- 44.5836
   d5$geo_from_source[i] <- FALSE
   
   i <- grepl("Syria", d5$country) & grepl("Breda", d5$location) 
   d5$longitude[i] <- 36.238
   d5$latitude[i] <- 33.551
   d5$geo_from_source[i] <- FALSE
   
   i <- grepl("Syria", d5$country) & grepl("Tel Hadya", d5$location) 
   d5$longitude[i] <- 36.936
   d5$latitude[i] <- 35.9917 
   d5$geo_from_source[i] <- FALSE
   
  
   i <- grepl("Uganda", d5$country) & grepl("Tororo", d5$location) 
   d5$longitude[i] <- 34.185
   d5$latitude[i] <- 0.679
   d5$geo_from_source[i] <- FALSE
   
   i <- grepl("Uganda", d5$country) & grepl("Abi", d5$location) 
   d5$longitude[i] <- 30.948
   d5$latitude[i] <- 3.08821 
   d5$geo_from_source[i] <- FALSE
   
   i <- grepl("Lebanon", d5$country) & grepl("Beirut", d5$location) 
   d5$longitude[i] <-  35.5018
   d5$latitude[i] <- 33.8950
   d5$geo_from_source[i] <- FALSE
   
   i <- grepl("Uzbekistan", d5$country) & grepl("Fergana Valley", d5$location) 
   d5$longitude[i] <- 71.798
   d5$latitude[i] <- 40.37373
   d5$geo_from_source[i] <- FALSE

   # Hojbakkegard raw coords (55.40, 12.80) land in Sweden; Univ. of Copenhagen farm is in Taastrup
   i <- grepl("Denmark", d5$country) & grepl("Hojbakkegard", d5$location)
   d5$longitude[i] <- 12.304
   d5$latitude[i] <- 55.668
   d5$geo_from_source[i] <- FALSE
   ## merge d and d5 
   
   d <- merge(d, d5, by= "site_id", all.x = TRUE, incomparables = NA)
   
   
   P <- carobiner::fix_name(d$crop)
   P <- gsub("bambarra groundnut", "bambara groundnut", P)
   P <- gsub("blister vetch|cyprus vetch|garden vetch|hungarian vetch|oneflower vetch|purple broad vetch|purple vetch|winter vetch", "vetch", P)
   P <- gsub("common ", "", P)
   P <- gsub("corn", "maize", P)
   P <- gsub("cereal rye", "rye", P)
   P <- gsub("cicercha purpurina|garden pea|red pea|sicklefruit fenugreek|white pea|yellow pea", "pea", P)
   P <- gsub("blue lupine", "blue lupin", P)
   P <- gsub("brassica campestris|rape", "rapeseed", P)
   P <- gsub("castorbean|hyacinthbean|moth bean|sieva bean", "common bean", P)
   P <- gsub("field mustard", "mustard", P)
   P <- gsub("fababean", "faba bean", P)
   P <- gsub("lupinus atlanticus|narrowleaf lupine", "white lupin", P)
   P <- gsub("hairy yellow vetch", "hairy vetch", P)
   P <- gsub("mungbean", "mung bean", P)
   P <- gsub("peanut", "groundnut", P)
   P <- gsub("pigeonpea", "pigeon pea", P)
   P <- gsub("white lupine", "white lupin", P)
   P <- gsub("sweet tarwi", "tarwi", P)
   P <- gsub("oat", "oats", P) 
   P <- gsub("fallow", "none", P) 
   P <- gsub("yellow lupine", "yellow lupin", P) 
   P <- gsub("horsegram", "lentil", P) ## not sure
   P <- gsub("garden tomato", "tomato", P)
   P <- gsub("rivet wheat|triticum sativum", "wheat", P)
   P <- gsub("upland cotton", "cotton", P)
   d$crop <- P
   d$yield_part[d$crop == "sweetpotato"] <- "roots"
   d$yield_part[d$crop %in% c("tomato", "watermelon")] <- "fruit"
   d$yield_part[d$crop == "pak choi"] <- "leaves"
   d$yield_part[d$crop == "cotton"] <- "seed"
   d$country[grepl("United States of America", d$country)] <- "United States"
#####  Process tillage file
 r6 <- read.csv(f6)
 rs_cm <- as.numeric(gsub(" or 100.0| or 36.0| or 36.0 or 100.0", "", r6$Tillage_Seeding_Row_Inter))
 sd_raw <- as.numeric(gsub(" or 75 or 90", "", r6$Tillage_Seeding_Density))
 sd_u <- r6$Tillage_Seeding_Density_Unit
 # Separate seed_density (seeds/ha) from seed_rate (kg/ha) using Tillage_Seeding_Density_Unit
 # 48 lentil rows labeled g.m-2 (100-400 -> 1000-4000 kg/ha, likely seeds.m-2) left NA
 seed_density <- ifelse(sd_u == "seeds.m-2", sd_raw * 10000,
    ifelse(sd_u == "seeds.m-1" & !is.na(rs_cm) & rs_cm > 0, sd_raw * 10000 / (rs_cm / 100), NA_real_))
 seed_rate <- ifelse(sd_u == "kg.ha-1", sd_raw, NA_real_)
  
 d6 <- data.frame(
    land_prep_method= ifelse(grepl("no till|seeding|Seeding", r6$Tillage_Presence_Tillage_Tool), "minimum tillage",
          ifelse(grepl("chisel plow|rototiller", r6$Tillage_Presence_Tillage_Tool), "tillage",
          ifelse(grepl("rotovator", r6$Tillage_Presence_Tillage_Tool), "rotovating",
          ifelse(grepl("hoe", r6$Tillage_Presence_Tillage_Tool), "hoeing",
          ifelse(grepl("moldboard plow|plow|till|harrow", r6$Tillage_Presence_Tillage_Tool), "tillage",
          ifelse(grepl("with hand", r6$Tillage_Presence_Tillage_Tool), "manual",
          ifelse(grepl("disc", r6$Tillage_Presence_Tillage_Tool), "disk tillage",
          ifelse(grepl("puddle", r6$Tillage_Presence_Tillage_Tool), "puddled", 
          ifelse(grepl("burn", r6$Tillage_Presence_Tillage_Tool), "slash and burn", "unknown"))))))))),
    row_spacing= rs_cm,
    plant_spacing= r6$Tillage_Seeding_Row_Intra,
    seed_density= seed_density,
    seed_rate= seed_rate,
    inoculated= ifelse(grepl("1", r6$Tillage_Seeding_Inoculation), TRUE, FALSE),
    IDCrop_Crop= r6$IDCrop_Crop
 )
 
 ### merge d and d6
 df <- merge(d, d6, by="IDCrop_Crop", all.x = TRUE)
 
 ### Process Fungicide/Herbicide/Insecticide file 
 
 r7 <- read.csv(f7, na=c("NULL", "NA"))
 dose_raw <- as.numeric(gsub(" or 104.00| or 600.00| or 450.00| or 212.00", "", r7$Weed_Insect_Fungi_Presence_Treatment_Chemical_Dose))
 dose_u <- r7$Weed_Insect_Fungi_Presence_Treatment_Chemical_Dose_Unit
 # Convert mass/area units to kg/ha; non-mass/concentration/seed-treatment units left NA
 dose_kg_ha <- ifelse(dose_u == "kg.ha-1", dose_raw,
    ifelse(dose_u == "g.ha-1", dose_raw / 1000, NA_real_))

 d7 <- data.frame(
    ###herbicide 
    herbicide_used= grepl("1", r7$Weed_Insect_Fungi_Presence_Weed),
    herbicide_amount= ifelse(grepl("1", r7$Weed_Insect_Fungi_Presence_Weed), dose_kg_ha, NA_real_),
    herbicide_product= tolower(ifelse(grepl("1", r7$Weed_Insect_Fungi_Presence_Weed), r7$Weed_Insect_Fungi_Presence_Treatment_Chemical_Dose_Product_Name, NA)),
    
    #### insecticide
    insecticide_used= grepl("1", r7$Weed_Insect_Fungi_Presence_Insect),
    insecticide_amount= ifelse(grepl("1", r7$Weed_Insect_Fungi_Presence_Insect), dose_kg_ha, NA_real_),
    insecticide_product= tolower(ifelse(grepl("1", r7$Weed_Insect_Fungi_Presence_Insect), r7$Weed_Insect_Fungi_Presence_Treatment_Chemical_Dose_Product_Name, NA)),
    
    ### fungicide
    fungicide_used= grepl("1", r7$Weed_Insect_Fungi_Presence_Fungi),
    fungicide_amount= ifelse(grepl("1", r7$Weed_Insect_Fungi_Presence_Fungi), dose_kg_ha, NA_real_),
    fungicide_product= tolower(ifelse(grepl("1", r7$Weed_Insect_Fungi_Presence_Fungi), r7$Weed_Insect_Fungi_Presence_Treatment_Chemical_Dose_Product_Name, NA)),
    IDCrop_Crop= r7$IDCrop_Crop
 ) 
 cols <- c("fungicide_product", "insecticide_product", "herbicide_product")
 d7 <- d7[!apply(d7[cols], 1, function(row) all(is.na(row))), ]
 
 ### Fixing herbicide (some check is still needed for unknown name)
 P <- carobiner::fix_name(d7$herbicide_product)
 P <- gsub("2-4-d", "2,4-D", P)
 P <- gsub("ally", "mesosulfuron-methyl", P)
 P <- gsub("aryloxyphenoxypropionate or cyclohexanedione", "bensulfuron", P)
 P <- gsub("assist|assure ii", "unknown", P)
 P <- gsub("basagran|bentazon", "bentazon, sodium salt", P)
 P <- gsub("bladex \\(cyanazine\\)", "cyanazine", P)
 P <- gsub("broadstrike \\(flumetsulam\\)", "florasulam", P)
 P <- gsub("bromoxynil and mcpa", "bromoxynil heptanoate", P)
 P <- gsub("buctril|mcpa", "bromoxynil heptanoate", P)
 P <- gsub("butachlor", "unknown", P)
 P <- gsub("carbetamide", "unknown", P) ## not sure
 P <- gsub("chlorothalonil", "unknown", P)
 P <- gsub("cypermethrin and diquat and dibromide|diquat|paraquat|paraquat and diquat|paraquat and diquat or glyphosate|paraquat or diquat or glyphosate", "diquat dibromide", P)
 P <- gsub("diclofop|hoegrass", "unknown", P)
 P <- gsub("difenzoquat", "unknown", P)
 P <- gsub("diflufenican", "diflufenican", P)
 P <- gsub("fusilade or haloxyfop|gallant \\(haloxyfop\\)|verdict \\(haloxyfop\\) or fusilade", "halosulfuron-methyl", P)
 P <- gsub("flurochloridon|fusilade|haloxyfop|quizalofop", "halosulfuron-methyl", P)
 P <- gsub("glean", "unknown", P)
 P <- gsub("imazamox", "imazamox, ammonium salt", P)
 P <- gsub("imazethapyr", "imazethapyr, ammonium salt", P)
 P <- gsub("pursuit \\(mazethapyr, ammonium salt\\)", "imazethapyr, ammonium salt", P)
 P <- gsub("metamitron", "unknown", P)
 P <- gsub("methabenzthiazuron", "unknown", P)
 P <- gsub("prometryne", "unknown", P)
 P <- gsub("prowl \\(pendimethalin\\)", "pendimethalin", P)
 P <- gsub("pyridate", "unknown", P)
 P <- gsub("roundup \\(glyphosate\\)", "glyphosate", P)
 P <- gsub("select \\(clethodim\\)", "clethodim", P)
 P <- gsub("sonalan", "clethodim", P)
 P <- gsub("stomp|stomp \\(pendimethalin\\)", "pendimethalin", P)
 P <- gsub("terbutryne|trebutryne", "terbutryn", P)
 P <- gsub("treflan|treflan \\(trifluralin\\)", "trifluralin", P)
 P <- gsub("trifluralin \\(trifluralin\\)", "trifluralin", P)
 P <- gsub("pursuit \\(imazethapyr, ammonium salt\\)", "imazethapyr, ammonium salt", P)
 P <- gsub("^bromoxynil$", "bromoxynil heptanoate", P)
 P <- gsub("sencor", "metribuzin", P)
 P <- gsub("brodal", "diflufenican", P)
 P <- gsub("sertin", "sethoxydim", P)
 P <- gsub("lontrel", "clopyralid", P)
 P <- gsub("achieve|grasp", "tralkoxydim", P)
 P <- gsub("^mecoprop$", "mecoprop-p", P)
 P <- gsub("^tribenuron$", "tribenuron-methyl", P)
 P <- gsub("^tigrex$", "diflufenican; mcpa", P)
 P <- gsub("^jaguar$", "bromoxynil heptanoate; diflufenican", P)
 P <- gsub(" or ", "; ", P)
 d7$herbicide_product <- P

 ### Fixing insecticide (some check is still needed for unknown name)
 P <- carobiner::fix_name(d7$insecticide_product)
 P <- gsub("graal|agral", "unknown", P)
 P <- gsub("benzene hexachloride", "gamma-cyhalothrin", P)
 P <- gsub("ddt", "unknown", P)
 P <- gsub("dipel", "unknown", P)
 P <- gsub("dursban \\(chlorpyrifos\\)", "chlorpyrifos", P)
 P <- gsub("fastac|dominex", "alpha-cypermethrin", P)
 P <- gsub("imidan", "phosmet", P)
 P <- gsub("karate", "lambda-cyhalothrin", P)
 P <- gsub("le mat \\(omethoate\\)", "unknown", P)
 P <- gsub("mancozeb", "none", P)## fungicide
 P <- gsub("monocrotophos", "unknown", P)
 P <- gsub("mancozebpyrethrin", "none", P)
 P <- gsub("pyrethroid", "cypermethrin", P)
 P <- gsub("sumathion", "tetramethrin", P)
 P <- gsub("thiodan", "endosulfan", P)
 P <- gsub("pyrethrin", "pyrethrins", P)
 P <- gsub("sevin", "carbaryl", P)
 P <- gsub("pirimor", "pirimicarb", P)
 d7$insecticide_product <- P

 ### Fixing Fungicide (some check is still needed for unknown name)
 P <- carobiner::fix_name(d7$fungicide_product) 
 P <- gsub("apron or crown", "metalaxyl", P)
 P <- gsub("apron", "metalaxyl", P)
 P <- gsub("bravo \\(chlorothalonil\\)", "chlorothalonil", P)
 P <- gsub("carbathiin", "carboxin", P)
 P <- gsub("crown", "metalaxyl", P)
 P <- gsub("dithane", "mancozeb", P)
 P <- gsub("dividend", "difenoconazole", P)
 P <- gsub("dursban \\(chlorpyrifos\\)", "chlorpyrifos", P)
 P <- gsub("germipro|ortho", "unknown", P)
 P <- gsub("helix", "difenoconazole", P)
 P <- gsub("lindane", "unknown", P)
 P <- gsub("ridomil", "metalaxyl", P)
 P <- gsub("rovral \\(iprodione\\)|^rovral$", "iprodione", P)
 P <- gsub("tebucanozole", "tebuconazole", P)
 P <- gsub("^tilt$", "propiconazole", P)
 P <- gsub("vincit \\(flutriafol\\)", "flutriafol", P)
 P <- gsub("jockey \\(fluquinconazole\\)", "fluquinconazole", P)
 P <- gsub("vitaflo", "thiram", P)
 P <- gsub("wakil \\(cymoxanil\\)", "cymoxanil", P)
 P <- gsub("wakil \\(fludioxonil\\)", "fludioxonil", P)
 P <- gsub("wakil \\(metalaxyl\\)", "metalaxyl", P)
 P <- gsub("wakil", "metalaxyl", P)
 d7$fungicide_product <- P

 i <- which(d7$fungicide_product == "chlorpyrifos")
 d7$insecticide_product[i] <- "chlorpyrifos"
 d7$insecticide_used[i] <- TRUE
 d7$fungicide_product[i] <- NA

 # Aggregate pesticide applications per IDCrop_Crop so yield rows are not duplicated
 agg_prod <- function(x) {
    u <- unique(x[!is.na(x) & nzchar(x)])
    if (length(u) == 0) NA_character_ else paste(u, collapse = "; ")
 }
 agg_amt <- function(x) {
    if (all(is.na(x))) NA_real_ else sum(x, na.rm = TRUE)
 }
 d7_agg <- do.call(rbind, lapply(split(d7, d7$IDCrop_Crop), function(sub) {
    data.frame(
       IDCrop_Crop = sub$IDCrop_Crop[1],
       herbicide_used = any(sub$herbicide_used, na.rm = TRUE),
       herbicide_amount = agg_amt(sub$herbicide_amount),
       herbicide_product = agg_prod(sub$herbicide_product),
       insecticide_used = any(sub$insecticide_used, na.rm = TRUE),
       insecticide_amount = agg_amt(sub$insecticide_amount),
       insecticide_product = agg_prod(sub$insecticide_product),
       fungicide_used = any(sub$fungicide_used, na.rm = TRUE),
       fungicide_amount = agg_amt(sub$fungicide_amount),
       fungicide_product = agg_prod(sub$fungicide_product),
       stringsAsFactors = FALSE
    )
 }))

 ### merge df and d7_agg (1-to-1 per IDCrop_Crop)
 df <- merge(df, d7_agg, by="IDCrop_Crop", all.x = TRUE)
 df <- df[!is.na(df$site_id), ]

 df$trial_id <- paste0(df$site_id, "_", df$IDRotation)
 df$plot_id <- as.character(df$IDCrop_Crop)
 
 df$IDCrop_Crop <- df$IDRotation <- df$year <- df$month <- df$site_id <- NULL

 carobiner::write_files(path, meta, df, issues=issues, notes=notes)
}

