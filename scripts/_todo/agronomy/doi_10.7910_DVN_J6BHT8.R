# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"In Ghana, Zai has been successfully been introduced on a limited scale to farmers in the East Gonja, East Mamprusi districts in the Northern region and Guru and Builsa district in Upper East region Presbyterian Agricultural Services. However, Zai farming is an innovative technology which involves the burial of manure/organic matter in holes/ pits and planting the crop later on top of the pit. The objectives of this study are to evaluate and disseminate the Zai and fertilizer Micro-dosing techniques on-farm; to undertake cost benefit analysis of the Zai and fertilizer Micro-dosing; to explore the potential increase in grain yield of Zai and fertilizer Micro-dosing over farmers practice in the Africa RISING intervention communities; to undertake comparative analysis of the effect of Zai and fertilizer Micro-dosing on maize,sorghum, and millet."

	issues <- "
	Days to maturity are 48-68 d (including maize), unusually short for physiological maturity; kept as recorded.
"

	notes <- "
	On-farm Zai and fertilizer microdosing trials on maize, millet, and sorghum in Kassena Nankana and Bongo, Upper East, Ghana.
	Fodder and total biomass (fresh/dry unstated) mapped to y_residue and y_total; harvested plants/ha mapped to plant_density.
	Community centroids assigned for Nyangua, Gia, and Samboligo (geo_from_source = FALSE); description mentions other districts not in Data.csv.
	Missing: Microdosing fertilizer rates (N/P/K left NA where fertilizer_used = TRUE), planting/harvest dates, irrigation, and yield moisture not reported.
	Not processed: PLNTHSD, NCOB, NPAN, and COBPAWT: per-plot counts/weights without plot area.
	Not processed: Community CSV files (Maize-Gia.csv etc.): repeat the same trials without units (Data.csv is the compiled table with Codebook.csv).
"

	uri <- "doi:10.7910/DVN/J6BHT8"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)
	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "IITA",
		publication = NA,
		project = "Africa RISING",
		data_type = "on-farm experiment",
		treatment_vars = "land_prep_method;fertilizer_used",
		response_vars = "yield;y_residue;y_total;plant_height",
		carob_effort = 0,
		carob_completion = 85,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon"
	)

	f <- ff[basename(ff) == "Data.csv"]
	r <- read.csv(f)
	dist <- c("1" = "Kassena Nankana", "2" = "Bongo")
	comm <- c("1" = "Nyangua", "2" = "Gia", "3" = "Samboligo")
	lat <- c("1" = 10.900, "2" = 10.883, "3" = 10.950)
	lon <- c("1" = -1.067, "2" = -1.117, "3" = -0.833)
	crop <- c("1" = "maize", "2" = "millet", "3" = "sorghum")
	trt <- c("1" = "Zai practice", "2" = "Zai + microdosing", "3" = "microdosing", "4" = "farmer practice")

	trt_code <- as.character(r$TRT)
	d <- data.frame(
		country = "Ghana",
		adm1 = "Upper East",
		adm2 = unname(dist[as.character(r$DIST)]),
		location = unname(comm[as.character(r$CMMTY)]),
		latitude = unname(lat[as.character(r$CMMTY)]),
		longitude = unname(lon[as.character(r$CMMTY)]),
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		geo_source = "gazetteer",
		crop = unname(crop[as.character(r$CRP)]),
		treatment = unname(trt[trt_code]),
		land_prep_method = ifelse(trt_code %in% c("1", "2"), "basins", "conventional"),
		fertilizer_used = trt_code %in% c("2", "3"),
		yield = as.numeric(r$GYD),
		y_residue = as.numeric(r$FODDER),
		y_total = as.numeric(r$TBMSS),
		yield_part = "grain",
		plant_height = as.numeric(r$PLNTH),
		maturity_days = as.numeric(r$DPHMTY),
		plant_density = as.numeric(gsub(",", "", r$NPLTHV)),
		harvest_index = as.numeric(r$HINDX),
		on_farm = TRUE,
		is_survey = FALSE
	)
	d$trial_id <- paste(d$crop, d$location, sep = "_")
	d$plot_id <- as.character(ave(seq_len(nrow(d)), d$trial_id, FUN = seq_along))
	d$record_id <- as.integer(seq_len(nrow(d)))

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
