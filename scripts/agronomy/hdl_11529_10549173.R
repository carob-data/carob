# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Data on performance of machine-led direct seeded rice (DSR) techniques compared to conventional rice transplanting in eastern India
  
Direct Seeded Rice (DSR) using seed-cum-fertilizer drill is an emerging rice establishment technique in India. How the two versions of DSR (zero-till & dust mulch) are comparable with the most common conventionally transplanted rice is less known. To fill the knowledge gap, CSISA in collaboration with Krishi Vigyan Kendra (KVK) conducted on-farm agronomic trial in eastern India covering different agro-climatic zones. The trial was conducted with 10 KVKs continuously for five years starting from 2017. Across the years and geographies, it was done on 1,315 farmers' fields. The dataset formed the foundational evidence to inform initial policy handles and invites researchers to plan further research. (2024-12-30)
"

notes <- "
	Converted BiomassYield from t/ha (7.4-18.8 t/ha) to kg/ha (* 1000) for dmy_total.
	Mapped PTR(Check) to land_prep_method = 'puddled' and planting_method = 'transplanting'; DSR treatments to 'none' and 'direct seeding'.
	Yield moisture and yield_isfresh are not reported in the dataset.
"

	uri <- "hdl:11529/10549173"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT;CU;IRRI;IFC",
		publication =NA,
		project = NA,
		data_type = "on-farm experiment",
		treatment_vars = "land_prep_method;planting_method",
		response_vars = "yield", 
		carob_completion = 100,
		carob_contributor = "Blessing Dzuda",
		carob_effort = NA,
		carob_date = "2025-11-18",
		design = NA
	)
	
	f <- ff[basename(ff) == "CSISA_IND_DSR_Trial_2017-21_Data.xlsx"]
	r <- carobiner::read.excel(f)

	remove_second_dot <- function(x) {
		char= "\\."
		pattern <- paste0("((?:[^", char, "]*", char, "){1}.*?)", char)
		sub(pattern, "\\1", x, perl = TRUE)
	}


	d <- data.frame(
		country = "India",
		planting_date=as.character(r$Year),
		crop="rice",
		adm1=r$State,
		adm2=r$District,
		adm3=r$Block,
		adm4=r$Village,
		longitude=r$Longitude,
		latitude=r$Latitude,
		treatment=r$Treatment,
		variety=r$Variety,
		seed_rate=r$SeedRate,
		transplanting_date=as.character(r$TransplantingDate),
		weeding_times=as.integer(r$ManualWeeding),
		irrigation_number=as.integer(r$IrrigationNumber),
		harvest_date=as.character(r$HarvestDate),
		dmy_total=r$BiomassYield * 1000,
		yield=r$GrainYield * 1000,
		#fertilizer_dap=as.character(r$TotalDAP),
		N_fertilizer=r$TotalNitrogen, # r$TotalUrea * .46 + r$TotalDAP *.18
		P_fertilizer=r$TotalDAP * .2, # r$TotalPhosphorus is P2O5
		K_fertilizer=r$TotalPotas * 0.83, #K2O to K (== (r$TotaMoP*0.60)/1.2051)
		seed_weight=as.numeric(remove_second_dot(r$TestWeight))
	)
		
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$irrigated <- TRUE
	d$geo_from_source <- TRUE

	d$yield_part <- "grain"
	d$land_prep_method <- ifelse(d$treatment == "PTR(Check)", "puddled", "none")
	d$planting_method <- ifelse(d$treatment == "PTR(Check)", "transplanting", "direct seeding")
	d$latitude <- ifelse(d$adm4 == "Ekamba", 25.64, d$latitude)
	d$longitude <- ifelse(d$adm4 == "Ekamba", 86.14, d$longitude)
	d$trial_id <- paste(d$adm2, d$adm4, as.character(d$planting_date), sep = "_")
	d <- unique(d)

	carobiner::write_files(path, meta, d, notes=notes)
}
