# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {
   
"Estimates of cropland nutrient budgets and nutrient use efficiencies at national to global scales have generally relied on average nutrient concentrations for quantifying nutrients removed in crops and by-products. Calculation of crop nutrient removal requires estimates of the yield of crop products (e.g. grain or beans) and crop residues (e.g. straw or stover) and the nutrient concentration of these components. Data for yields of crop products are often readily available, but those of crop residues are not. The harvest index can be used to estimate the quantity of crop residue from available data on crop product yields. Nutrients removed in harvested crops are the major source of nutrient losses. The availability of more locally relevant crop coefficients can improve the granularity of estimates for nutrient budgets and use efficiencies.  To aid this, field experimental data were collated for major crops from August 2020 to improve estimates of crop harvest index and nutrient concentrations of crop products and crop residues. This dataset contains available data from published scientific articles or theses. Articles were manually checked for relevant data (generally as summary statistics) and transferred into a standardised format. Initially, these articles were selected based on relevance to maize, rice, soybeans and wheat and for nitrogen, phosphorus, potassium and sulphur. It is envisioned this dataset will increase in scope over time, in terms of included nutrients and crops to further improve crop nutrient budgets and use efficiency estimates across the world"
  
issues <- "
	Mixed organic+mineral rows (~398 rows) have OM_used=TRUE and OM_type set, but the source CSV only reports a single combined nutrient total so *_fertilizer on those mixed rows still includes the organic share.
	Geographic coordinates (longitude and latitude) are missing for 198 rows because the corresponding location and ADM1 information are also missing.
	The yields in doi:10.5061/dryad.j3tx95xhc are dry; they are the same as dmy_storage here, or about 0.85 of the yield.
"

notes <- "
	Global compilation of ~500 published articles; clearly impossible upstream unit/decimal entry typos in specific articles are set to NA (seed_density > 5e7, soil_bd < 0.1 or > 3, 100x-1000x grain/residue nutrient typos, soil_N_total > 10000 or < 50 mg/kg, Art15/94 soil_P > 1500, Art96 soil_S > 1000, Art11 soil_Ca > 20000, Art468/53 10x yield typos, Art210 Cu/Zn, Art309 zeolite rock totals, Art185 FYM P, Art500 Zero-N control N).
	Pure organic rows (280 rows across 30 articles) are moved from *_fertilizer into N/P/K/Ca/Fe/Mg_organic with OM_used=TRUE, OM_type, and N/P/K_fertilizer=0.
	Remaining high rates are published trials kept as reported (e.g. Art534 potato N=1000, Art33/500 Full-N soybean 640-894, Art86 soybean P=490/K=930, Art71/173 elemental S=300-1014, Art488 liming Ca=1214, Art413 peat SOM 49-59%).
	duplicate_in: 1702 records of maize from 85 papers are also in doi:10.5061/dryad.j3tx95xhc.
"

   uri <- "doi:10.5061/dryad.djh9w0w4m"
   group <- "agronomy"
   ff  <- carobiner::get_data(uri, path, group)

  
   meta <- carobiner::get_metadata(uri, path, group, major=12, minor=NA, 
      data_organization = "WUR;APNI;IFA",
      publication="doi:10.1007/s10705-024-10381-6", 
      related_to = "overlaps:doi_10.5061_dryad.j3tx95xhc",
      project=NA, 
      data_type= "compilation", 
      response_vars= "yield", 
      treatment_vars = "N_fertilizer; P_fertilizer; K_fertilizer", 
      carob_contributor= "Cedric Ngakou", 
      carob_effort = NA,
      carob_date="2025-05-31"
   )
   
   
   f <- ff[ basename(ff)=="Summary_statistics_data_from_articles.csv"]
   
   ## Processing data 
   r <- unique(read.csv(f))
   
   d <- data.frame(
      trial_id = paste0(r$Article_ID, "-", r$Experiment_Number),
	  treatment= trimws(r$Treatment_Name),
      rep= r$Replicate_n,
      country= trimws(r$Country),
      adm1= trimws(r$State_province),
	  location = trimws(r$Nearest_town_city),
      elevation= r$GPS_coordinates_altitude,
      latitude= r$GPS_lat_DD,
      longitude= r$GPS_long_DD,
      #r$Annual_rainfall_mean_mm_year,
      rain= r$Actual_rainfall_during.trial_mm, 
      irrigation_method= 
	     ifelse(grepl("Sprinkler|spinkler|sprinklers|sprinkler", r$Irrigation_method_Name), "sprinkler", 
         ifelse(grepl("Pre-watering humidity|Irrigated at booting|Irrigated at silking|Drought-stressed|flexible gated|soil|average", r$Irrigation_method_Name), "unknown", 
         ifelse(grepl("Furrow|furrow", r$Irrigation_method_Name), "furrow", 
         ifelse(grepl("pivot|Pivot", r$Irrigation_method_Name), "center pivot sprinkler",
         ifelse(grepl("border", r$Irrigation_method_Name), "border",
         ifelse(grepl("surface", r$Irrigation_method_Name), "surface", r$Irrigation_method_Name)))))),

      soil_WHC_sat = r$Soil_moisture_._WHC,
      irrigation_amount= r$Actual_irrigation_mm,
   
   ### Process plot management data
   
      plot_area= ifelse(r$Plot_area == 0, NA, r$Plot_area),
      land_prep_method= 
	       ifelse(grepl("conventional tillage|Conventional|convential|cultural practices were|conventional", r$Cultivation_method_Name), "conventional",
           ifelse(grepl("Manual|hand|manual|Hand", r$Cultivation_method_Name), "manual", 
           ifelse(grepl("Conservation", r$Cultivation_method_Name), "minimum tillage", 
           ifelse(grepl("Ploughing|Ploughed|ploughing|plough", r$Cultivation_method_Name), "ploughing",
           ifelse(grepl("rotavator|rotation", r$Cultivation_method_Name),"rotovating",
           ifelse(grepl("Continuous spring barley|Spring barley|Planted with interrow|Plots were seeded|low-input|Organic|plowed with cultivar|rain-proof shelter|vibrocultivator", r$Cultivation_method_Name), "unknown", 
           ifelse(grepl("Reduced tillage", r$Cultivation_method_Name), "reduced tillage" ,
           ifelse(grepl("seedling transplanting|Transplantation|transplanted", r$Cultivation_method_Name), "transplanting" , 
           ifelse(grepl("Seeds dribbled ", r$Cultivation_method_Name), "dibbling", r$Cultivation_method_Name))))))))),
      
      previous_crop= 
	       ifelse(grepl("barley", r$Previous_crop_Name ),"barley", 
           ifelse(grepl("lupin", r$Previous_crop_Name), "white lupin",
           ifelse(grepl("Wheat|wheat", r$Previous_crop_Name), "wheat", 
           ifelse(grepl("soybean", r$Previous_crop_Name), "soybean",
           ifelse(grepl("Potato", r$Previous_crop_Name), "potato", 
           ifelse(grepl("maize|Zea mays L.", r$Previous_crop_Name), "maize", r$Previous_crop_Name)))))),
   
      planting_date= as.character(as.Date(ifelse(r$Sowing_date_DD_MM_YY == 0, NA, r$Sowing_date_DD_MM_YY), origin="1899-12-30")),
      harvest_date= r$Date_harvest_YYYYMMDD, 
      #r$Latin_name,
      #crop= r$Crop_original,
      crop= tolower(r$Crop_standardised),
      variety= trimws(r$Crop_variety),
      #r$Crop_variety_release_Year,
      #r$Crop_variety_other,
     # intercrops= r$Intercrop_name_Name,
      seed_density= ifelse(r$Sow_density_Seeds_m2 == 0, NA, r$Sow_density_Seeds_m2) * 10000,
      plant_density= ifelse(r$Harvest_density_Plants_m2 == 0, NA, r$Harvest_density_Plants_m2) * 10000,
      fertilizer_type= 
	     ifelse(grepl("zospirilum brasiliense|extra calcium added|Government |recommendations|mineral|planting time", r$Fertiliser_type_Name), "unknown", 
         ifelse(grepl("Combination| Conventional", r$Fertiliser_type_Name), "NPK",
         ifelse(grepl("organic", r$Fertiliser_type_Name), "unknown", 
         ifelse(grepl("N: Urea, P: Triple super phosphate, K:", r$Fertiliser_type_Name),"NPK;urea", 
         ifelse(grepl("N: Urea; P: Di-ammonium phosphate ", r$Fertiliser_type_Name), "urea;DAP", 
         ifelse(grepl("N: Urea; P: Bio-activated", r$Fertiliser_type_Name), "urea;unknown;MOP", r$Fertiliser_type_Name)))))),
      N_fertilizer= r$Fertiliser_N_kg_N_ha,
      P_fertilizer= r$Fertiliser_P_kg_P_ha,
      K_fertilizer= r$Fertiliser_K_kg_K_ha,
      S_fertilizer= r$Fertiliser_S_kg_S_ha,
      Ca_fertilizer= r$Fertiliser_Ca_kg_Ca_ha,
      Mg_fertilizer= r$Fertiliser_Mg_kg_Mg_ha,
      B_fertilizer= r$Fertiliser_B_kg_B_ha,
      Cl_fertilizer= r$Fertiliser_Cl_kg_Cl_ha,
      Cu_fertilizer= r$Fertiliser_Cu_kg_Cu_ha,
      Fe_fertilizer= r$Fertiliser_Fe_kg_Fe_ha,
      Mn_fertilizer= r$Fertiliser_Mn_kg_Mn_ha,
      Mo_fertilizer= r$Fertiliser_Mo_kg_Mo_ha,
      Zn_fertilizer= r$Fertiliser_Zn_kg_Zn_ha,
      N_fixation= r$N_fixation_kg_N_ha,
      #r$pc_Ndfa

   ## Process yield data
      #fwy_cobs= r$CobY_mean_kg_fresh_ha,
      yield= r$CPY_mean_kg_fresh_ha,
      yield_moisture= (1 - r$CPCon_DM_mean_kg_DM_kg_fresh) * 100, # kg DM / kg fresh -> % moisture
      yield_isfresh= ifelse(!is.na(r$CPY_mean_kg_fresh_ha) & is.na(r$CPCon_DM_mean_kg_DM_kg_fresh), TRUE, NA),
      fwy_residue= r$CRY_mean_kg_fresh_ha,
      fwy_total= r$AGY_mean_kg_fresh_ha,
      dmy_storage= r$CPY_mean_kg_DM_ha,
      #dmy_cobs= r$CobY_mean_kg_DM_ha,
      dmy_residue= r$CRY_mean_kg_DM_ha,
      dmy_total= r$AGY_mean_kg_DM_ha,
      harvest_index= ifelse(r$HI_mean_Unitless <= 1, r$HI_mean_Unitless * 100, r$HI_mean_Unitless), # unitless -> % (2 studies already in %)
      geo_from_source= TRUE,
      on_farm= NA, 
      is_survey= FALSE,
      yield_part= "grain", 
      
   

   ## Process nutrient content  data (0 in raw CSV is a missing-value placeholder)
      grain_protein= ifelse(r$CPCon_Prot_mean_kg_kg_DM == 0, NA, r$CPCon_Prot_mean_kg_kg_DM) * 100,  # kg/kg DM -> %
      grain_N= ifelse(r$CPCon_N_mean_kg_kg_DM == 0, NA, r$CPCon_N_mean_kg_kg_DM) * 1000,
      grain_P= ifelse(r$CPCon_P_mean_kg_kg_DM == 0, NA, r$CPCon_P_mean_kg_kg_DM) * 1000,
      grain_K= ifelse(r$CPCon_K_mean_kg_kg_DM == 0, NA, r$CPCon_K_mean_kg_kg_DM) * 1000,
      grain_S= ifelse(r$CPCon_S_mean_kg_kg_DM == 0, NA, r$CPCon_S_mean_kg_kg_DM) * 1000,
      grain_Ca= ifelse(r$CPCon_Ca_mean_kg_kg_DM == 0, NA, r$CPCon_Ca_mean_kg_kg_DM) * 1000,
      grain_Mg= ifelse(r$CPCon_Mg_mean_kg_kg_DM == 0, NA, r$CPCon_Mg_mean_kg_kg_DM) * 1000,
      grain_B= ifelse(r$CPCon_B_mean_kg_kg_DM == 0, NA, r$CPCon_B_mean_kg_kg_DM) * 1000,
      grain_Cl= ifelse(r$CPCon_Cl_mean_kg_kg_DM == 0, NA, r$CPCon_Cl_mean_kg_kg_DM) * 1000,
      grain_Cu= ifelse(r$CPCon_Cu_mean_kg_kg_DM == 0, NA, r$CPCon_Cu_mean_kg_kg_DM) * 1000,
      grain_Fe= ifelse(r$CPCon_Fe_mean_kg_kg_DM == 0, NA, r$CPCon_Fe_mean_kg_kg_DM) * 1000,
      grain_Mn= ifelse(r$CPCon_Mn_mean_kg_kg_DM == 0, NA, r$CPCon_Mn_mean_kg_kg_DM) * 1000,
      grain_Mo= ifelse(r$CPCon_Mo_mean_kg_kg_DM == 0, NA, r$CPCon_Mo_mean_kg_kg_DM) * 1000,
      grain_Zn= ifelse(r$CPCon_Zn_mean_kg_kg_DM == 0, NA, r$CPCon_Zn_mean_kg_kg_DM) * 1000,
	  
	  # this should be a fraction between 0 and 1, but some are too low, some are too high. None seem good
      #residue_protein= r$CRCon_Prot_mean_kg_kg_DM, 

      residue_N= ifelse(r$CRCon_N_mean_kg_kg_DM == 0, NA, r$CRCon_N_mean_kg_kg_DM) * 1000,
      residue_P= ifelse(r$CRCon_P_mean_kg_kg_DM == 0, NA, r$CRCon_P_mean_kg_kg_DM) * 1000,
      residue_K= ifelse(r$CRCon_K_mean_kg_kg_DM == 0, NA, r$CRCon_K_mean_kg_kg_DM) * 1000,
      residue_S= ifelse(r$CRCon_S_mean_kg_kg_DM == 0, NA, r$CRCon_S_mean_kg_kg_DM) * 1000,
      residue_Ca= ifelse(r$CRCon_Ca_mean_kg_kg_DM == 0, NA, r$CRCon_Ca_mean_kg_kg_DM) * 1000,
      residue_Mg= ifelse(r$CRCon_Mg_mean_kg_kg_DM == 0, NA, r$CRCon_Mg_mean_kg_kg_DM) * 1000,
      residue_B= ifelse(r$CRCon_B_mean_kg_kg_DM == 0, NA, r$CRCon_B_mean_kg_kg_DM) * 1000,
      residue_Cl= ifelse(r$CRCon_Cl_mean_kg_kg_DM == 0, NA, r$CRCon_Cl_mean_kg_kg_DM) * 1000,
      residue_Cu= ifelse(r$CRCon_Cu_mean_kg_kg_DM == 0, NA, r$CRCon_Cu_mean_kg_kg_DM) * 1000,
      residue_Fe= ifelse(r$CRCon_Fe_mean_kg_kg_DM == 0, NA, r$CRCon_Fe_mean_kg_kg_DM) * 1000,
      residue_Mn= ifelse(r$CRCon_Mn_mean_kg_kg_DM == 0, NA, r$CRCon_Mn_mean_kg_kg_DM) * 1000,
      residue_Mo= ifelse(r$CRCon_Mo_mean_kg_kg_DM == 0, NA, r$CRCon_Mo_mean_kg_kg_DM) * 1000,
      residue_Zn= ifelse(r$CRCon_Zn_mean_kg_kg_DM == 0, NA, r$CRCon_Zn_mean_kg_kg_DM) * 1000, ## mg/g

   ## process Soil data (0 in raw CSV is a missing-value placeholder)

      soil_clay= r$Soil_clay_.,
      soil_silt= r$Soil_silt_.,
      soil_sand= r$Soil_sand_.,
      soil_type= r$Soil_texture_Name,
      #soil_texture= r$Soil_class_Name,
      soil_pH= ifelse(!is.na(r$Soil_pH_H2O_1.1_Number) & r$Soil_pH_H2O_1.1_Number > 0, r$Soil_pH_H2O_1.1_Number,
               ifelse(!is.na(r$Soil_pH_H2O_1.2.5_Number) & r$Soil_pH_H2O_1.2.5_Number > 0, r$Soil_pH_H2O_1.2.5_Number,
               ifelse(!is.na(r$Soil_pH_H2O_1.5_Number) & r$Soil_pH_H2O_1.5_Number > 0, r$Soil_pH_H2O_1.5_Number, NA))),
     
      soil_pH_CaCl2= ifelse(r$Soil_pH_CaCl2_Number == 0, NA, r$Soil_pH_CaCl2_Number),
      # Most values are in mg/cm3 (930-1530 -> g/cm3 by /1000); a few are already in g/cm3 (0.76-1.84)
      soil_bd= ifelse(r$Soil_Bulk_density_mg_cm3 == 0, NA,
               ifelse(r$Soil_Bulk_density_mg_cm3 >= 100 & r$Soil_Bulk_density_mg_cm3 <= 3000,
                      r$Soil_Bulk_density_mg_cm3 / 1000, r$Soil_Bulk_density_mg_cm3)),
      soil_SOC= ifelse(!is.na(r$Soil_SOC_K2Cr2O7_g_C_kg) & r$Soil_SOC_K2Cr2O7_g_C_kg > 0, r$Soil_SOC_K2Cr2O7_g_C_kg / 10,
                ifelse(!is.na(r$Soil_Carbon_Wakley_Black_g_C_kg) & r$Soil_Carbon_Wakley_Black_g_C_kg > 0, r$Soil_Carbon_Wakley_Black_g_C_kg / 10, NA)), # g/kg -> %
      soil_N_total= ifelse(r$Soil_NC_Kjeldahl_g_N_kg == 0, NA, r$Soil_NC_Kjeldahl_g_N_kg) * 1000, # g/kg -> mg/kg
      #r$Soil_Carbon_test_1_g_C_kg,
      #r$Soil_N_.Parco2020._kg_N_ha,
      #r$Soil_N_.De.Silva.2008._kg_N_ha,
      #r$Soil_K_.Black._kg_K_ha,
      soil_S= ifelse(!is.na(r$Soil_S_Mehlich.3_mg_S_kg), r$Soil_S_Mehlich.3_mg_S_kg, r$Soil_S_available_mg_S_kg),
      #r$Soil_S_.Method.2._mg_S_kg,
      soil_P= ifelse(!is.na(r$Soil_P_Olsen_mg_kg), r$Soil_P_Olsen_mg_kg,
              ifelse(!is.na(r$Soil_P_Bray_1_mg_P_kg), r$Soil_P_Bray_1_mg_P_kg,
              ifelse(!is.na(r$Soil_P_Mehlich.3_mg_P_kg) & r$Soil_P_Mehlich.3_mg_P_kg > 0, r$Soil_P_Mehlich.3_mg_P_kg,
                     r$Soil_P_Bray_2_mg_P_kg))),
      p_method = ifelse(!is.na(r$Soil_P_Olsen_mg_kg), "Olsen",
                 ifelse(!is.na(r$Soil_P_Bray_1_mg_P_kg), "Bray1",
                 ifelse(!is.na(r$Soil_P_Mehlich.3_mg_P_kg) & r$Soil_P_Mehlich.3_mg_P_kg > 0, "Mehlich3",
                 ifelse(!is.na(r$Soil_P_Bray_2_mg_P_kg), "Bray2", NA_character_)))),
      #r$Soil_K_dry_mg_K_kg,
      #r$Soil_K_wet_mg_K_kg,
      soil_K_exch= r$Soil_K_exchangeable_mg_K_kg / 390.983, # mg/kg -> cmol(+)/kg
      soil_K= r$Soil_K_.Mehlich.3._mg_K_kg,
      #r$Soil_K_.Method.1._mg_K_kg,
      soil_Fe= r$Soil_FE_DETPA_extractable_mg_kg,
      soil_Zn= r$Soil_Zn_DETPA_extractable_mg_kg,
      soil_Ca= r$Soil_Ca_Mehlich.3_mg_Ca_kg,
      soil_pH_KCl= ifelse(r$Soil_pH_KCl_Number == 0, NA, r$Soil_pH_KCl_Number),
	  	  
      soil_SOM= ifelse(r$Soil_OM_. == 0, NA, r$Soil_OM_.),
      #r$Soil_N_Alkaline_permanganate_kg_N_ha,
      soil_Cu= r$Soil_Cu_DETPA_extractable_mg_kg,
      soil_Mn= r$Soil_Mn_DETPA_extractable_mg_kg
      #soil_NO3= r$Soil_NO3._.Dumas_method._mg_kg,
      #soil_NH4= r$Soil_NH4._.Dumas_method._mg_kg
      #r$Soil_Ca_.ammonium_acetate._mg_kg,
      #r$Soil_Mg_.ammonium_acetate._mg_kg,
      #r$Soil_K_.ammonium_acetate._mg_kg
   )
   
	soilmeta <- data.frame(variable=c("soil_K", "soil_Ca", "soil_Fe", "soil_Zn", "soil_Cu", "soil_Mn"), method=c("Mehlich3", "Mehlich3", rep("DTPA", 4)))

	# Separate purely organic rows from inorganic *_fertilizer (must run before merge(d, geo) reorders rows)
	ft_raw <- r$Fertiliser_type_Name
	tr_raw <- r$Treatment_Name
	om_pat <- "manure|compost|sludge|biochar|litter|slurry|slurrry|vermi|cake|straw|dung|chicken|cow|swine|pig|poultry|fym|humic|seaweed|meal|bone|blood|guano|digestate|(?<!in)organic"
	min_pat <- "urea|npk|dap|map|ssp|tsp|mop|sop|kcl|superphosphate|super phosphate|superphosephate|nitrate|sulfate|sulphate|phosphate|potash|mineral|inorganic|k2s04|k2so4|can\\b|uan\\b|calcium di-phosphate|ammonium|n:|p:|k:|;\\s*n$|bio sulphur"
	is_om <- !is.na(ft_raw) & grepl(om_pat, ft_raw, ignore.case = TRUE, perl = TRUE)
	is_min <- (!is.na(ft_raw) & grepl(min_pat, ft_raw, ignore.case = TRUE, perl = TRUE)) |
	          (!is.na(tr_raw) & grepl("\\+.*(npk|urea|dap|ssp|tsp|mop|kcl|mineral|chemical)", tr_raw, ignore.case = TRUE, perl = TRUE))
	pure_om <- is_om & !is_min

	d$OM_used <- ifelse(is_om, TRUE, NA)
	get_om_type <- function(s) {
		if (is.na(s)) return(NA_character_)
		s <- tolower(s)
		out <- character()
		if (grepl("vermicompost", s)) out <- c(out, "vermicompost")
		if (grepl("compost", gsub("vermicompost|composted sewage sludge", "", s))) out <- c(out, "compost")
		if (grepl("composted sewage sludge", s)) out <- c(out, "treated sewage sludge")
		else if (grepl("sewage sludge|sludge", s)) out <- c(out, "sewage sludge (dried, municipal)")
		if (grepl("broiler litter", s)) out <- c(out, "broiler litter")
		if (grepl("poultry|chicken", s)) out <- c(out, "poultry manure")
		if (grepl("slurry|slurrry|digestate", s)) out <- c(out, "liquid manure")
		if (grepl("swine manure|pig manure", s)) out <- c(out, "swine manure (dried)")
		if (grepl("sheep manure", s)) out <- c(out, "sheep manure (dried)")
		if (grepl("cow manure|cattle|beef cattle|cow dung", s)) out <- c(out, "cattle dung")
		if (grepl("farmyard|farm yard|fym|fallmanure|springmanure|concentrated manure|goat manure", s) ||
		    (grepl("manure", s) && length(out) == 0)) out <- c(out, "farmyard manure")
		if (grepl("leaf litter", s)) out <- c(out, "leaf litter")
		if (grepl("biochar", s)) out <- c(out, "biochar")
		if (grepl("blood meal", s)) out <- c(out, "blood meal")
		if (grepl("bone meal", s)) out <- c(out, "bone meal")
		if (grepl("soybean meal", s)) out <- c(out, "soy meal")
		if (grepl("straw", s)) out <- c(out, "straw")
		if (grepl("cake", s)) out <- c(out, "oil cake")
		if (grepl("seaweed", s)) out <- c(out, "seaweed (dried)")
		if (length(out) == 0) out <- "unknown"
		paste(unique(out), collapse = "; ")
	}
	d$OM_type <- ifelse(is_om, vapply(ft_raw, get_om_type, character(1)), NA_character_)

	d$N_organic <- ifelse(pure_om, d$N_fertilizer, NA_real_)
	d$P_organic <- ifelse(pure_om, d$P_fertilizer, NA_real_)
	d$K_organic <- ifelse(pure_om, d$K_fertilizer, NA_real_)
	d$Ca_organic <- ifelse(pure_om, d$Ca_fertilizer, NA_real_)
	d$Fe_organic <- ifelse(pure_om, d$Fe_fertilizer, NA_real_)
	d$Mg_organic <- ifelse(pure_om, d$Mg_fertilizer, NA_real_)

	d$N_fertilizer[pure_om] <- 0
	d$P_fertilizer[pure_om] <- 0
	d$K_fertilizer[pure_om] <- 0
	for (fc in c("S_fertilizer", "Ca_fertilizer", "Mg_fertilizer", "B_fertilizer", "Cl_fertilizer",
	             "Cu_fertilizer", "Fe_fertilizer", "Mn_fertilizer", "Mo_fertilizer", "Zn_fertilizer")) {
		d[[fc]][pure_om] <- NA_real_
	}
	d$fertilizer_type[pure_om] <- "none"

	refs = paste0(r$First_author_name, " & ", r$Second_author_name, ", ", r$Year_published, ". ", r$Title_of_article, ". ",
			r$Journal_title, " ", r$Journal_vol, ": ", r$Page_numbers, ". ", r$DOI)
	refs <- gsub("& et al", "et al.", refs)
	refs <- gsub("\\.\\.", ".", refs)
	refs <- gsub("\n| NA", "", refs)
	refs <- gsub(" NA:", ":", refs)
	d$reference <- gsub("‐", "-", refs)
	

   ## Fixing country names Ethopia
   d$country[grepl("United States of America|USA", d$country)] <-"United States"
   d$country[grepl("Republic of Côte d'Ivoire", d$country)] <-"Côte d'Ivoire"
   d$country[grepl("Ethopia", d$country)] <-"Ethiopia"
   d$country[grepl("Irak", d$country)] <-"Iraq"
   
   i <- grepl("0", d$country)
	# from paper ETH Eschikon
	# Eschikon 33, 8315 Lindau, Schweiz
	d$country[i] <- "Switzerland"
	d$latitude[i] <- 47.45065
	d$longitude[i] <- 8.68200
   d$geo_from_source[i]= FALSE
	   
   ## RH do not remove records! You can remove set bad lon/lat to NA if you must
   ## d <- d[!grepl("06°13'N,16°24'E", d$elevation),] ## coord not in land
   ## RH article says: experiments were conducted at Agroscope-Changins (16° 24′ E, 06° 13′ N; altitude: 445 m)
   ## 16 shoudl be 46; but the station is even better identified on Gmaps.
   i <- grepl("06°13'N,16°24'E", d$elevation)
   d$longitude[i] <- 6.2334
   d$latitude[i] <- 46.3979 
   d$geo_from_source[i]= FALSE

## RH  d$elevation <- NULL
	elv <- strsplit(d$elevation, "altitude")
	elv <- gsub("of|above sea level|above sealevel|metres|m", "", sapply(elv, \(i) ifelse(length(i) == 2, i[2], NA)))
	d$elevation <- as.numeric(elv)

	d$elevation[i] <- 445 
   
### solving conflict Error 
   i <- grepl("Cordoba", d$adm1) & grepl("Argentina", d$country)
   d$longitude[i] <- -d$longitude[i]
   d$latitude[i] <- -d$latitude[i]
   i <- grepl("Cordoba", d$adm1) & grepl("Spain", d$country)
   d$longitude[i] <- -4.8
   d$geo_from_source[i]= FALSE
   i <- grepl("Normandy", d$adm1) & grepl("France", d$country)
   d$longitude[i] <- -0.87750000 ## took it from original data
   d$latitude[i] <- 49.03167
   i <- grepl("Sicily", d$location) & grepl("Italy", d$country)
   d$longitude[i] <- 14.6561
   d$latitude[i] <- 37.4004
   d$geo_from_source[i]= FALSE
   
   i <- grepl("Indiana", d$adm1)
   d$longitude[i] <- -abs(d$longitude[i])
   d$geo_from_source[i]= FALSE

   
   geo <- data.frame(
      adm1= c("Punjab","Vysočina", "Khuzestan", "Mymensingh", "Baghdad", "Macedonia", "Central Java", "South Sulawesi Province","Sao Paulo", "Apulia", "New South Wales"),
      country= c("India", "Croatia", "Iran", "Bangladesh","Iraq", "Greece", "Indonesia", "Indonesia", "Brazil", "Italy", "Australia"),
      lon= c(75.05825, 15.63795, 48.206189,  90.4148, 44.3593, 22.98505, 110.1360, 119.88941, -50.15194, 15.9650, 146.6184),
      lat= c(30.30610, 49.49499, 30.597726, 24.747, 33.3247, 40.53592, -7.1466, -3.667005, -25.01333, 41.193183, -32.41697 )
 
   ) 
   d <- merge(d, geo, by= c("country", "adm1"), all.x = TRUE)
   d$longitude[!is.na(d$lon)] <- d$lon[!is.na(d$lon)]
   d$latitude[!is.na(d$lat)] <- d$lat[!is.na(d$lat)]
   d$geo_from_source[!is.na(d$lat)]= FALSE
   d$lat <- d$lon <- NULL
   d$country[grepl("Vysočina", d$adm1)] <-"Czech Republic"
   

	# match planting date
	d$harvest_date[d$harvest_date == "2029-09-25"] <- "2020-09-25"
	d$harvest_date[d$harvest_date == "1899-12-31"] <- NA
  
	i <- d$planting_date == "2017-05-01" & d$harvest_date == "2018-09-25"
	d$harvest_date[i] <- "2017-09-25" ## Liu et al has same dates in both years. Here taking first year.

	i <- d$planting_date == "2017-05-11" & d$harvest_date == "2018-10-02"
	d$planting_date[i] <- "2017-05-07" ## Zhang et al have two years
	d$harvest_date[i] <- "2017-08-28" ## These are for 2017

	i <- d$planting_date == "2007-06-13" & d$harvest_date == "2008-09-10"
	d$planting_date[i] <- "2008-06-12" ## Sharma et al 
	d$harvest_date[i] <- "2008-09-15"
	i <- d$planting_date == "2008-06-16" & d$harvest_date == "2009-09-13"
	d$planting_date[i] <- "2009-06-15" ## Sharma et al 
	d$harvest_date[i] <- "2009-09-13" 

	i <- is.na(d$planting_date) & (!is.na(r$Year_experiment)) & (nchar(r$Year_experiment) == 4)
	d$planting_date[i] <- r$Year_experiment[i]
	d$harvest_date[i] <- r$Year_experiment[i]

	d$irrigated <- FALSE
   d$irrigated[!is.na(d$irrigation_amount)] <- TRUE
  
   ## Fixing method
   P <- carobiner::fix_name(tolower(d$land_prep_method))
   P <- gsub("inoculation|0", "none",  P)
   P <- gsub("strip till", "strip tillage",  P)
   P <- gsub("direct seeding rice", "direct seeding",  P)
   P <- gsub("machine sowed and harvested", "mechanized line sowing", P)
   P <- gsub("spot-planting|dibbling method", "dibbling", P)
   P <- gsub("drill seeding", "mechanized", P)
   P <- gsub("direct seed|no till|no-tillage|no-till|no tillage", "direct seeding", P)
   P <- gsub("paddy|liming pre sowing" , "unknown", P)
   P <- gsub("flooded|herbicide isoproturon|biodynamic|bioorganic", "unknown", P)
   P <- gsub("vibrocultivator (5cm depth)|organic|intensive", "unknown", P)
   P <- gsub("autmoated rolling rainout shelter", "mechanized", P)
   P <- gsub("rain shelter", "unknown",  P)
   P <- gsub("non-fertilized", "unknown",  P)
   P <- gsub("direct seeding rice" , "direct seeding", P)
   P <- gsub("strip tillageage" , "strip tillage", P) 
   P <- gsub("direct sowing" , "direct seeding", P)
   P <- gsub("\\(nt)" , "", P)
   d$land_prep_method <- P
   d$land_prep_method[grepl("plowing", d$land_prep_method)] <- "reduced tillage"
  
    ### Fixing fertilizer type 
   fer <- carobiner::fix_name(tolower(d$fertilizer_type))
   fer <- gsub("monoammonium phosphate", "MAP", fer)
   fer <- gsub("single super phosphate|superphosphate|single superphosephate|singe super phosphate|suerphosphate", "SSP", fer)
   fer <- gsub("triple superphosphate|triple super phosphate|triple super phospate", "TSP", fer)
   fer <- gsub("potassium chloride", "KCl", fer)
   fer <- gsub("diammonium phosphate|di-ammonium phosphate|ammonium phosphate|dap", "DAP", fer)
   fer <- gsub("P2O5 and K20","NPK", fer)
   fer <- gsub("ammonium nitrate", "AN", fer)
   fer <- gsub("calcium superphosphate", "SPCa", fer)
   fer <- gsub("sulfur coated urea", "SCU", fer)
   fer <- gsub("potassium dihydrogen phosphate|potassium dihyrogen phosphate", "MKP", fer)
   fer <- gsub("no fertilizer", "control", fer)
   fer <- gsub("calcium-magnesium phosphate", "CMP", fer)
   fer <- gsub("muriate of potash", "MOP", fer)
   fer <- gsub("potassium sulphate|sulphate of potash", "SOP", fer)
   fer <- gsub("organic fertilizer soybean meal and maize straw", "unknown", fer)
   fer <- gsub("polymer and sulfur-coated urea|poly-coated urea|polymer coated urea", "SCU", fer)
   fer <- gsub("potassium sulphate|potassium sulfate", "SOP", fer)
   fer <- gsub("microelements foliar application|new yara legume|old yara legume", "unknown", fer)
   fer <- gsub("inorganic fertiliser| solution", "", fer)
   fer <- gsub("mustard cake|cropking600s|humic acid|seaweed extract", "unknown", fer)
   fer <- gsub("ammonium sulfate|ammonium sulphate", "DAS", fer)
   fer <- gsub("ammonium thiosulfate", "ATS", fer)
   fer <- gsub("amminium bicarbonate", "(NH₄)HCO3", fer)
   fer <- gsub("amminium bicarbonate", "CaHPO4", fer)
   fer <- gsub("calcium sulfate", "gypsum", fer)
   fer <- gsub("zinc sulphate", "ZnSO4", fer)
   fer <- gsub("boric acid", "H3BO3", fer)
   fer <- gsub("npk|np|n + p + kcl|n, p2o5, k2o", "NPK", fer)
   d$fertilizer_type <- fer
   
   
   # List of Normalized names of fertilizer 
   normalized_names <- c("urea", "SSP", "SOP", "H3BO3", "ZnSO4", "CaHPO4", 
                "\\(NH₄\\)HCO3", "ATS", "DAS", "CMP", "SCU", "KCl", 
                "TSP", "AN", "MAP", "gypsum", "NPK", "none", "unknown")
   
   # Create the regex pattern
   pattern <- paste0("\\b(", paste( normalized_names, collapse = "|"), ")\\b")
   
   # Extract matches 
   d$fertilizer_type <- sapply(
      regmatches(d$fertilizer_type, gregexpr(pattern, d$fertilizer_type, perl = TRUE)),
      function(x) if (length(x) > 0) paste(x, collapse = "; ") else "unknown"
   )
   
   ### Fixing irrigation method 
   P <- carobiner::fix_name(tolower(d$irrigation_method))
   
   P <-  gsub("Overhead |irrigation|-irrigation|ene|", "", P)
   P <-  gsub("rainfed", "none", P)
   P <-  gsub("irrigated\\; None|irrigation bar|irrigated weekly", "unknown", P)
   P <-  gsub("non-irrigated|no|0|none ", "none", P)
   P <-  gsub("flooding\\?|flooded", "continuous flooding", P)
   P <-  gsub("boom|irrigated & not irrigated|ssc| bar|ci|tape", "unknown", P)
   P <-  gsub("irrigarted|pre-sowing|channel|siphon|paddy", "unknown", P)
   P <-  gsub("3 day interval flooding|11 day interval flooding", "continuous flooding", P) ## not sure
   P <-  gsub("drip unknown|drip ", "drip", P)
   P <-  gsub("nonene", "none", P)
   P <-  gsub("flood ", "continuous flooding", P)
   P <-  gsub("irrigated; none|irrigated & nonet irrigated|irrigated|unknonewn|unknown ", "unknown", P)
   P <-  gsub("basin ", "basin", P)
   P <-  gsub("surface ", "surface", P)
   P <-  gsub("unknwon", "unknown", P)
   P[P==""] <- NA
   d$irrigation_method <- P
   
### Fixing crop names
   P <- carobiner::fix_name(tolower(d$previous_crop))
   P <- gsub("\\(solanum lycopersicum l.)|\\(cucumis melo l.))|\\(helianthus annuus l.)|spring|winter", "", P)
   P <- gsub("sugar beets \\(beta vulgaris)", "sugarbeet", P)
   P <- gsub("rye \\(secale cereale)", "rye", P)
   P <- gsub("tef \\(eragrostis tef \\(zucc.)trotter)", "teff", P)
   P <- gsub("berseem \\(trifolium alexandrinum)", "berseem clover", P)
   P <- gsub("\\(sesamum indicum l.)", "sesame", P)
   P <- gsub("\\(sorghum bicolor \\(l)moench)|\\(glycine max \\(l.) merr.)|\\(oryza sativa l.)", "", P)
   P <- gsub("\\(brassica napus l., cultivar eminem-baer)|\\(phaseolus vulgaris l., cultivar torcaza-inia)|\\(brassica napus l. \\(eminem-baer))", "", P)
   P <- gsub("\\(phaseolus vulgaris l. \\(torcaza-inia))", "", P)
   P <- gsub("\\(beta vulgaris l.)|\\(raphanus sativus l.)|\\(avena sativa)|\\(secale cereale l.)|\\(beta vulgaris l.)", "", P)
   P <- gsub("simsim sesame", "sesame", P)
   P <- gsub("tomato and spinach", "tomato; spinach", P)
   P <- gsub("maize \\(zea mays)", "maize", P)
   P <- gsub("no crop for previous 3 years.", "none", P)
   P <- gsub("black-oats|oats|green oat|oat| oat ", "oats", P)
   P <- gsub("0", "unknown", P)
   P <- gsub("linon usitatissimum", "flax", P)
   P <- gsub("^triticum aestivum l.", "wheat", P)
   P <- gsub("carrots", "carrot", P)
   P <- gsub("soybeans|soyeansoy beans\\?|soyean", "soybean", P)
   P <- gsub("soybeans|soy common beans\\?", "soybean", P)
   P <- gsub("peas", "pea", P)
   P <- gsub("alfalfa|medicago sativa|medic", "lucerne", P)
   P <- gsub("common vetch", "vetch", P)
   P <- gsub("soy beans\\?", "soybean", P)
   P <- gsub("beta vulgaris", "beetroot", P)
   P <- gsub("cajanus cajan", "pigeon pea", P)
   P <- gsub("canola|oilseed rape|rape", "rapeseed", P)
   P <- gsub("cereals", "cereal", P)
   P <- gsub("fodder radish", "radish", P)
   P <- gsub("spelt", "wheat", P)
   P <- gsub("sudangrass", "sorghum", P)
   P <- gsub("sugarbeet", "sugar beet", P)
   P <- gsub("corn", "maize", P)
   P <- gsub("fallow", "none", P)
   P <- gsub("bean ", "bean", P)
   P[P=="bean"] <- "common bean"
   d$previous_crop <- trimws(P)
   #d$previous_crop[d$previous_crop=="bean"]  <- "common bean"
   
   ### Fixing crop names
   P <- carobiner::fix_name(d$crop)
   P <- gsub("alfalfa", "lucerne", P)
   P <- gsub("indian mustard", "brown mustard", P)
   P <- gsub("soybeans", "soybean", P)
   P <- gsub("linseed flax", "flax", P)
   d$crop <- P
   d$yield_part <- ifelse(is.na(d$crop), NA,
                   ifelse(d$crop == "potato", "tubers",
                   ifelse(d$crop == "lucerne", "aboveground biomass",
                   ifelse(d$crop %in% c("common bean", "cotton", "faba bean", "brown mustard", "lablab", "flax", "pea", "rapeseed", "soybean"), "seed", "grain"))))
   d$land_prep_method <- trimws(d$land_prep_method)
   pm <- c("dibbling", "direct seeding", "manual", "mechanized", "mechanized line sowing", "transplanting")
   d$planting_method <- ifelse(d$land_prep_method %in% pm, d$land_prep_method, NA)
   d$land_prep_method[d$land_prep_method %in% pm] <- NA
   d$irrigation_method <- trimws(d$irrigation_method)
   d$fertilizer_type <- trimws(d$fertilizer_type)

   # Null out clearly impossible upstream unit/decimal typos in specific source articles (see ## ISSUES)
   # seed_density: Art397 (4.32e8) and Art427 (3.21e8) entered seeds/ha in seeds/m2 column
   d$seed_density[d$seed_density > 5e7] <- NA
   # soil_bd: Art351 (141000) and one study (1.41e-6) are 1e5x / 1e-6x typos
   d$soil_bd[d$soil_bd < 0.1 | d$soil_bd > 3] <- NA
   # grain & residue nutrient 100x-1000x high typos (e.g. Art453 rice N/Fe/Zn/Cu/Mn, Art54 rice Zn,
   # Art339 maize protein 67-92%, Art27 soybean residue_P 95-114, Art217 wheat residue_N 90-122,
   # Art88 soybean grain_K 128, Art343 wheat grain_P 26-38)
   d$grain_N[d$grain_N > 100] <- NA
   d$grain_K[d$grain_K > 60] <- NA
   d$grain_P[d$grain_P > 20] <- NA
   d$grain_Fe[d$grain_Fe > 5] <- NA
   d$grain_Zn[d$grain_Zn > 2] <- NA
   d$grain_Cu[d$grain_Cu > 0.5] <- NA
   d$grain_Mn[d$grain_Mn > 2] <- NA
   d$grain_protein[d$grain_protein > 60] <- NA
   d$residue_N[d$residue_N > 80] <- NA
   d$residue_P[d$residue_P > 20] <- NA
   d$residue_Zn[d$residue_Zn > 5] <- NA
   # grain & residue nutrient 100x-1000x low typos (double-divided by 1000 in upstream compilation:
   # Art4, Art101, Art103, Art209, Art306, Art315)
   d$grain_K[d$grain_K < 0.05] <- NA
   d$grain_P[d$grain_P < 0.05] <- NA
   d$grain_Mg[d$grain_Mg < 0.01] <- NA
   d$grain_Ca[d$grain_Ca < 0.005] <- NA
   d$grain_Fe[d$grain_Fe < 0.0005] <- NA
   d$grain_Zn[d$grain_Zn < 0.0005] <- NA
   d$grain_Mn[d$grain_Mn < 0.0005] <- NA
   d$residue_N[d$residue_N < 0.1] <- NA
   d$residue_P[d$residue_P < 0.01] <- NA
   # soil 10x-1000x unit errors:
   # soil_N_total > 10000 mg/kg (>1% N on mineral croplands with C:N = 0.3-1.5, e.g. Art92/127/152/197/207/304/405/425/477/513)
   # and < 50 mg/kg (<0.005% N, double-divided in Art44/72/111/119/369/383/388/407/435)
   d$soil_N_total[d$soil_N_total > 10000 | d$soil_N_total < 50] <- NA
   d$soil_P[d$soil_P > 1500] <- NA
   d$soil_S[d$soil_S > 1000] <- NA
   d$soil_Ca[d$soil_Ca > 20000] <- NA
   # yield single-row 10x decimal typos: Art468 rice (53224 vs median 5395) and Art53 wheat (24850 vs median 2776)
   i <- (d$crop == "rice" & d$yield > 25000) | (d$crop == "wheat" & d$yield > 20000)
   d$yield[i] <- NA
   d$dmy_storage[i] <- NA
   # fertilizer upstream errors & non-fertilizer rock totals:
   # Art210 mineral NPK 40-25-33 row has 1000x unit typo for Cu (1040) and Zn (2795 kg/ha)
   i <- grepl("^210-", d$trial_id) & grepl("40:25:33", d$treatment)
   d$Cu_fertilizer[i] <- NA
   d$Zn_fertilizer[i] <- NA
   # Art309 (Amiri 2021) entered bulk zeolite rock elemental oxide content as K (up to 4303), Fe (up to 2609), Ca (up to 1008)
   i <- grepl("^309-", d$trial_id)
   d$K_fertilizer[i & d$K_fertilizer > 1000] <- NA
   d$Fe_fertilizer[i & d$Fe_fertilizer > 200] <- NA
   d$Ca_fertilizer[i & d$Ca_fertilizer > 300] <- NA
   # Art185 (Zenebe 2021) miscalculated FYM P 10-20x too high (405/810/1215 + 60.72 kg P/ha)
   i <- grepl("^185-", d$trial_id) & d$P_fertilizer >= 400
   d$P_fertilizer[i] <- NA
   # Art500 (Cafaro La Menza 2020) copied Full-N rates (876-890 kg/ha) onto Zero-N control rows
   i <- grepl("^500-", d$trial_id) & grepl("Zero", d$treatment)
   d$N_fertilizer[i] <- NA
   ### Fill missing longitude and latitude using location info
   geo <- data.frame(
   	country = c("Bangladesh", "Canada", "China", rep("Egypt", 4), rep("India", 5), "Iran", "Nepal", "New Zealand", rep("Rwanda", 2), "Saudi Arabia", "Serbia", "Spain", rep("Switzerland", 5), "Thailand", rep("Turkey", 3), "Ukraine", rep("United States", 8), "Rwanda", "Turkey", "Turkey", "United States", "Canada"),
   	location = c("Mymensingh", "Vaudreuil", "Shihezi", "Mansoura", "Kafr El-Shaikh", "Giza", "Ismailia", "Sopore", "Mandla", "Akola", "Karimnagar", "New Delhi", "Shiraz", "Bhaktapur", "Lincoln", "Bugesera", "Kayonza", "Riyadh", "Zemun Polje", "Carmona", "Basel", "Oensingen", "Ellighausen", "Cadenazzo", "Changins", "Ubon Ratchathani", "Merkez", "Kuyulutatlar", "Suvermez", "Sumy", "Hastings", "Becker", "Wayne", "Livingston", "Orleans", "Genesee", "Ontario", "Cayuga", "Kamoyi", "Kuyulutatlar1", "Kuyulutatlar2", "Geneseec", "average of Canberry, Carman"),
   	lon = c(90.384519, -74.051480, 86.077647, 31.358130, 30.612168, 31.211806, 32.277082, 74.462567, 80.581634, 77.192116, 79.132804, 77.209006, 52.537804, 85.426168, 172.486024, 30.158911, 30.658247, 46.716010, 20.324201, -5.641291, 7.587826, 7.711047, 9.135086, 8.945876, 6.235051, 105.326954, 29.092646, 34.562356, 31.224222, 34.802772, -98.389888, -95.676185, -75.304510, -88.563113, -78.227283, -83.727430, -117.610653, -76.570078, 29.89817, 34.561, 34.562, -78.1937, -99.6894),
   	lat = c(24.888931, 45.399407, 44.298834, 31.040777, 31.155758, 29.987075, 30.604377, 34.286912, 22.687107, 20.761812, 18.434812, 28.613895, 29.606022, 27.671113, -43.639610, -2.232950, -1.861585, 24.638916, 44.872293, 37.471788, 47.558108, 47.287489, 47.613337, 46.150995, 46.400385, 15.187968, 41.134454, 38.371169, 39.028502, 50.911977, 40.586132, 46.929824, 41.626441, 40.868249, 43.224451, 43.022003, 34.030882, 42.809341, -2.00521, 38.367, 38.368, 43.0009, 52.0472)
   )
   
   d <- merge(d, geo, by = c("country", "location"), all.x = TRUE)
   dx <- is.na(d$longitude)|is.na(d$latitude)
   d$longitude[dx] <- d$lon[dx]
   d$latitude[dx] <- d$lat[dx]
   d$geo_from_source[dx] <- FALSE
   d$geo_source[dx] <- "Geocode using OpenStreetMap"
   d$lon <- d$lat <- NULL
   ## Use of adm1 since the location is missing
   i <- grepl("Egypt", d$country) & grepl("Sohag Governorate", d$adm1)
   d$longitude[i] <- 31.7651
   d$latitude[i] <- 26.5013
   d$geo_from_source[i] <- FALSE
   d$geo_source[i] <- "Google Maps"	
# removing one duplicate
	d <- unique(d)
	d$record_id <- seq_len(nrow(d))
	dlong <- data.frame(
		record_id = d$record_id,
		soil_P = d$soil_P,
		method = d$p_method
	)
	dlong <- dlong[!is.na(dlong$soil_P), ]
	d$soil_P <- d$p_method <- NULL

	# maize of 85 papers that are also in j3tx95xhc; found by paper and yield. The paper is the first part of trial_id
	paper <- c(
		6, 8, 12, 13, 16, 22, 26, 28, 29, 31, 32, 34, 41, 44, 48, 49, 60, 62, 63, 69, 70, 79, 80, 83, 84, 89, 90, 94, 95, 97,
		98, 99, 103, 104, 105, 106, 108, 109, 117, 118, 128, 132, 133, 134, 135, 137, 138, 139, 140, 142, 146, 190, 192, 197, 198, 200, 201, 204, 205, 206,
		207, 212, 220, 228, 236, 300, 301, 324, 325, 326, 327, 328, 329, 331, 332, 333, 335, 336, 337, 338, 339, 340, 341, 342, 354
	)
	d$duplicate_in <- ifelse((d$crop %in% "maize") & (sub("-.*", "", d$trial_id) %in% paper), "doi_10.5061_dryad.j3tx95xhc", NA)

	carobiner::write_files(path, meta, d, long=dlong, var_meta=soilmeta, issues=issues, notes=notes)
}


