# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"Maize crop cut data from farmer's field collected at Odisha plateau ecology."

issues <- "
	The two yields in the raw data do not agree with the number of plants and the weight of 10 cobs.
	GYLD is the weight of the grain at 15% moisture divided by 12 m2, and GYLD_15 is the same divided by 18 m2.
	The codebook has 15 m2 for the number of plants. With 15 m2 the yields would be 20% higher than GYLD_15,
	with a mean of 5745 and not 4786 kg/ha. GYLD_15 is used, as before.
	The amount of herbicide is 400 g per acre; it is not known if that is product or active ingredient.
"

notes <- "
	The herbicide amount was in g per acre; it is now in kg/ha (0.99 and not 400).
	fertilizer_type was \"DAP\", \"KCl\" and \"urea\" for one farm each in turn. All farmers used DAP and urea.
	Urea is the sum of two top dressings, and KCl of a basal dose and one top dressing.
	The yield assumes that all plants have one cob: it is the number of plants times the weight of the grain per cob.
	The coordinates have two decimals.
"

	uri <- "hdl:11529/11054"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)
	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=1,
		project="CSISA",
		publication= NA,
		data_organization = "CIMMYT",
		data_type="crop-cuts",
		response_vars = "yield",
		treatment_vars = "none",
		carob_contributor="Robert Hijmans",
		carob_date="2024-01-27",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100,
		design = NA
	)


	f <- ff[basename(ff) == "CSISA_OD_Maize_Kharif_CropCut_2016_FinalDV.csv"]
	r <- read.csv(f)

	d <- data.frame(
		hhid = as.character(r$FID),
		crop="maize", 
		yield_part="grain", 
		season=tolower(r$SEASON), 
		country = "India", 
		adm1="Odisha", 
		adm2 = r$DIST, 
		longitude = r$LONG, 
		latitude=r$LAT,
		geo_from_source=TRUE,
		geo_uncertainty = 800,
		field_size = r$AREA * 0.404686,
		plot_area = 15,
		crop_cut = TRUE,
		variety = r$VAR, 
		planting_method = carobiner::replace_values(tolower(r$MSOW), "machine", "mechanized", FALSE),
		herbicide_product=tolower(r$HRBCDE), 
		herbicide_amount=r$HRBCDE_AMT / 1000 / 0.404686,
		herbicide_timing = as.character(r$HRBCDE_DAS), 
		plant_density = 10000 * r$PLNT_NO / 15 ,
		shelling_percentage = 100 * r$C10_GRWT / r$C10_WT,
		yield = r$GYLD_15 * 1000,
		yield_moisture = 15
	)

	d$trial_id <- as.character(1:nrow(d))
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	d$planting_date = as.character(as.Date(carobiner::eng_months_to_nr(r$DSOW), "%d-%m-%y"))

	d$herbicide_used <- d$herbicide_product != "none" 
	d$herbicide_timing[!d$herbicide_used] <- NA 
	d$herbicide_amount[!d$herbicide_used] <- NA 

	fert <- data.frame(
		dap = r$DAP,
		urea = r$UR_1 + r$UR_2,
		mop = r$MoP_Basal + r$MoP_1
	) / 0.404686
	
	d$P_fertilizer <- fert$dap * .201
	d$K_fertilizer <- fert$mop * .498
	d$N_fertilizer <- fert$dap * .180 + fert$urea * 0.46
	d$fertilizer_type <- ifelse(fert$mop > 0, "DAP; urea; KCl", "DAP; urea")
	d$N_splits <- 2L + (r$UR_2 > 0)
	sowing <- as.Date(d$planting_date)
	# DAP at sowing, two times urea, and KCl
	days <- cbind(0, r$UR_1_DAS, ifelse(r$UR_2 > 0, r$UR_2_DAS, NA), ifelse(r$MoP_1 > 0, r$MoP_1_DAS, NA))
	d$fertilizer_date <- sapply(seq_len(nrow(r)), function(i) paste(sowing[i] + sort(unique(days[i, ])), collapse="; "))
	d$herbicide_dates <- ifelse(d$herbicide_used, as.character(sowing + r$HRBCDE_DAS), NA)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)

}

