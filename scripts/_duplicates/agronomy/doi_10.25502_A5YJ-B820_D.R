# R script for "carob"
# license: GPL (>=3)

## DUPLICATE
# All 182 records are also in doi:10.25502/bf6e-0181/d, that has the same two yield files, and also soil, weather and fertilizer cost data.

carob_script <- function(path) {
   
"The use of mineral fertilizer and organic inputs with an improved and local variety of cassava allow firstly to identify nutrient limitations to cassava production, and secondly to investigate the effects of variety and combined application of mineral and organic inputs on cassava growth and yields in the highland conditions of the Democratic Republic of Congo (DR Congo). Data on growth parameters, yields and yield components of the improved and local varieties of cassava, economic analysis and soil parameters, collected during two growing cycles of cassava are presented. 

The data support a research article which is under review “Increased cassava growth and yields through improved variety use and fertilizer application in the highlands of South Kivu, Democratic Republic of Congo” [1]. Data on plant height and diameter was measured throughout the growing period of the crop while the data on the storage root, stem, tradable storage root and non-tradable storage root was determined at 12 months after planting (MAP) of the field experiments. The economic analysis was performed using a simplified financial analysis where the additional benefits were calculated relative to the respective control treatments while the total costs included the purchasing prices of fertilizer and the additional net benefits, the revenue from the increased storage root yields due to fertilizer application. The value cost ratio (VCR) was calculated as the additional net benefits over the cost of fertilizer purchase."
   
issues <- "
	NPK+(Ca,Mg,S,Zn) supplies Ca, Mg, S, and Zn, and FYM treatments supply farmyard manure, but secondary nutrient and FYM rates are not reported in the files.
	Cassava fresh stem weights reach 42,700 kg/ha (above the 21,000 kg/ha terminag bound for fwy_stems); kept as reported.
"

notes <- "
	Deduplicated 39 overlapping rows shared between varietyfertilizer_effect_data.csv and nutrient-response_data.csv using unique().
	Elemental N-P-K rates (100-22-83 kg/ha, i.e., 100 N, 50 P2O5, 100 K2O) assigned to non-omitted treatments and 0 to omitted nutrients; FYM treatments mapped to OM_used and OM_type.
	Missing: harvest_date, yield_moisture (not reported in source files).
"

	uri <-  "doi:10.25502/A5YJ-B820/D"
	group <- "agronomy" 
	ff <- carobiner::get_data(uri, path, group)
  
	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		publication= "doi:10.1016/j.fcr.2023.109056",
		data_organization = "IITA",
		carob_contributor="Cedric Ngakou",
		carob_effort = NA,
		carob_date="2023-10-01",
		data_type="on-farm experiment",
		project=NA, 
		response_vars= "yield;fwy_stems;plant_height",
		treatment_vars="variety;N_fertilizer;P_fertilizer;K_fertilizer;OM_used"
	)
	
	
	# read the dataset
	r1 <- read.csv(ff[grep("Fertilizer_Effect_Data.csv", basename(ff), ignore.case=TRUE)])  
	r2 <- read.csv(ff[grep("Nutrient.response_Data.csv", basename(ff), ignore.case=TRUE)])  
	
	### process Variety&Fertilizer file()
	
	vrs <- c("ID", "Site", "Village", "Season", "Replicate", "Fertilizer", "Variety","FW_StorageRoot", "H12MAP", "FW_Stem")
	d <- rbind(r1[,vrs], r2[,vrs])
 
	colnames(d) <- c("ID", "adm2", "location", "season", "rep", "treatment", "variety", "yield","plant_height", "fwy_stems")
	
	d$yield <- d$yield*1000  # FW_StorageRoot is fresh storage-root yield, t/ha -> kg/ha
	d$fwy_stems <- d$fwy_stems*1000 # FW_Stem is fresh stem weight, t/ha -> kg/ha 
	# add columns
	d$country <- "Democratic Republic of the Congo"
	d$crop <- "cassava" 
	
	d$trial_id <- paste(d$location, d$season, sep = "_")
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- FALSE
	d$ID <- NULL
	d$adm1 <- "Sud-Kivu"
	d$yield[d$yield==""] <- NA
	d <- d[!is.na(d$yield) & trimws(d$treatment) != "", ]
	# elemental N-P-K rates (100 kg N, 22 kg P, 83 kg K/ha); omitted nutrients = 0
	d$N_fertilizer <- ifelse(grepl("N", d$treatment) & d$treatment != "None", 100, 0)
	d$P_fertilizer <- ifelse(grepl("P", d$treatment), 22, 0)
	d$K_fertilizer <- ifelse(grepl("K", d$treatment), 83, 0)
	d$fertilizer_used <- (d$N_fertilizer > 0) | (d$P_fertilizer > 0) | (d$K_fertilizer > 0)
	d$OM_used <- grepl("FYM", d$treatment)
	d$OM_type <- ifelse(d$OM_used, "farmyard manure", "none")
### add long and lat coordinate
	geoc <- data.frame(location=c("Kasheke","Cibanda","Cibandja","Muhongoza","Munanira"),
				latitude=c(-2.1518846,-2.1065462,-2.1065462,-2.0976667,-2.1057639),
				longitude=c(28.8560076,28.9186227,28.9186227,28.9069167,28.9202472),
				geo_from_source = FALSE)
	
	d <- merge(d,geoc,by="location")

	d$yield_part <- "roots" 
	d$planting_date <- ifelse(d$season == "LR2014", "2014", "2015")
	
	d$season <- "long rains"
	d$yield_isfresh <- TRUE # dictionary: FW_StorageRoot is fresh weight
	d <- unique(d)

	carobiner::write_files(meta, d, path=path, issues=issues, notes=notes)
	
}


