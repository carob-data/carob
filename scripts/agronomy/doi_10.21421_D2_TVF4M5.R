# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Management options to improve millet and sorghum productivity, rainy season 2015.
"

issues <- "
	Hill density per ha and NPK grade are not reported, so NPK fertilizer rates (for fertilized plots) and Striga density cannot be computed.
"

notes <- "
	Management options trial at Maradi, Niger (2015 rainy season), factorial RCBD with 3 blocks.
	ICSV 1049, Kapelga, and Sariaso 11 are sorghum varieties (alongside Local var), so crop is set to sorghum.
	Striga hill counts were converted to striga_infected (presence/absence) because hill density per ha is unknown; striga_trial = FALSE.
	No-mineral-fertilizer control plots have N, P, and K set to 0; fertilized plots remain NA because hill density and NPK grade are unreported.
	Plant height converted from m to cm, harvest index from fraction to %, and stover yield taken as dmy_residue.
	11 plots have missing grain yield (kept in d); harvest_date and yield_moisture are not reported.
	NOT PROCESSED: No of hills with striga (raw count per plot), Vigeur developpement (1-3 vigor score), Proportion/Yield of healthy and damaged heads, Yield head.
"

	uri <- "doi:10.21421/D2/TVF4M5"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "ICRISAT",
		publication = NA,
		project = NA,
		design = "factorial RCBD with 3 replications",
		data_type = "experiment",
		treatment_vars = "treatment;seed_treatment;OM_used;fertilizer_used;N_fert_level;variety",
		response_vars = "yield;dmy_residue;dmy_total;plant_height;harvest_index;emergence_days;heading_days;flowering_days;maturity_days;striga_infected",
		carob_date = "2026-11-08",
		carob_contributor = "Ajith S",
		carob_completion = 75,
		carob_effort = 0.5
	)

	f <- ff[basename(ff) == "Data file of Managment options to improve Millet and Sorghum productivity rainy season 2015.xlsx"]
	r <- carobiner::read.excel(f, sheet="Managment options", na=c("", "NA"))
	r2 <- carobiner::read.excel(f, sheet="Productivity rainy season", na=c("", "NA"))
	names(r) <- trimws(names(r))

	fert <- trimws(r[["Minerals l"]])
	no_fert <- fert == "No Min fert"
	striga_hills <- as.numeric(r2[["No of hills with striga"]][match(r$PlotNo, r2$PlotNo)])

	d <- data.frame(
		trial_id = "Maradi_2015",
		country = "Niger",
		adm1 = "Maradi",
		location = "Maradi",
		latitude = 13.4957,
		longitude = 7.1060,
		geo_from_source = TRUE,
		crop = "sorghum",
		planting_date = "2015",
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = FALSE,
		rep = as.integer(r$Block),
		plot_id = as.character(r$PlotNo),
		variety = trimws(r[["Millet_genotype l"]]),
		treatment = paste(trimws(r[["Seed treatment l"]]), trimws(r[["Organic amend l"]]), fert, sep = "; "),
		seed_treatment = ifelse(trimws(r[["Seed treatment l"]]) == "No Apron", "none", "Apron"),
		OM_used = trimws(r[["Organic amend l"]]) != "No Org Man",
		fertilizer_used = !no_fert,
		N_fert_level = fert,
		N_fertilizer = ifelse(no_fert, 0, NA_real_),
		P_fertilizer = ifelse(no_fert, 0, NA_real_),
		K_fertilizer = ifelse(no_fert, 0, NA_real_),
		emergence_days = as.numeric(r$DEm_Est_JDay),
		heading_days = as.numeric(r$HA_50),
		flowering_days = as.numeric(r$DF_50),
		maturity_days = as.numeric(r$DM_50),
		plant_height = as.numeric(r[["Hauteur moyenne plants"]]) * 100,
		striga_trial = FALSE,
		striga_infected = striga_hills > 0,
		dmy_residue = as.numeric(r$StoHvYld_M_gPlot),
		dmy_total = as.numeric(r[["Biomass total"]]),
		yield = as.numeric(r$GYld_E_1to5),
		yield_part = "grain",
		yield_isfresh = NA,
		harvest_index = as.numeric(r$HI_C_pct) * 100
	)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
