# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
EiA SAA Usecase Nigeria, maize sowing window validation experiment dataset, 2023.

The dataset was obtained from 3 locations (BUK, TOFA, and Tudunwada) in Kano state, Nigeria. 
The dataset consists of a split plot experiment with sowing window as the main plot and varieties as the sub plot.
6 varieties were used for the experiment representing early, medium and late maturity groups. 
Six sowing windows with a week interval was used in the experiment.
"

issues <- "
	Tudun Wada plots 119 and 121 have unusually low V8 plant heights (4.8 and 9.8 cm); kept as reported.
"

notes <- "
	Date_of_planting in buk.csv (PW4 7/4/2023, PW5 7/11/2023) and tudun-wada.csv (PW4 7/5/2023, PW5 7/12/2023) was stored in m/d/Y format instead of d/m/Y and was corrected to July 2023 to match the weekly sowing sequence.
	Tudun Wada plot 216 had LAI_At_V8 = 130 (impossible outlier) and 4 plots (BUK 334; Tofa 236, 302, 331) had PAR_B > PAR_A (negative frac_int_radiation); these corrupted values were set to NA.
	Total_dry_matter_g_per_ha in tofa.csv and tudun-wada.csv has the same magnitude (8,352-17,246) as Total_dry_matter_kg_per_ha in buk.csv and is treated as kg/ha.
	Not reported in source: harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer.
	Not processed: data_dictionary4.csv (column definitions only).
"

	uri <- "doi:10.25502/4473-kb25/d"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = NA,
		project = "EiA; SAA",
		design = "Split-plot experiment",
		data_type = "on-station experiment",
		treatment_vars = "planting_date;variety",
		response_vars = "yield;dmy_total;dmy_leaves;dmy_stems;harvest_index;plant_height;LAI;frac_int_radiation;anthesis_days;tassling_days;silking_days;maturity_days",
		carob_contributor = "Stella Muthoni",
		carob_date = "2026-09-21",
		carob_completion = 80,
		carob_effort = 3
	)

	f1 <- ff[basename(ff) == "buk.csv"]              # Bayero University Kano
	f2 <- ff[basename(ff) == "tofa.csv"]             # Tofa LGA
	f3 <- ff[basename(ff) == "tudun-wada.csv"]       # Tudun Wada LGA

	r1 <- read.csv(f1, na.strings = ".")
	r2 <- read.csv(f2, na.strings = ".")
	r3 <- read.csv(f3, na.strings = ".")

	## BUK
	pdate1 <- carobiner::replace_values(r1$Date_of_planting,
		c("7/4/2023", "7/11/2023"), c("04/07/2023", "11/07/2023"))
	d1 <- data.frame(
		plot_id = as.character(r1[["Plot_no"]]),
		country = "Nigeria",
		adm1 = "Kano",
		location = "Bayero University, Kano",
		latitude = 11.9792,
		longitude = 8.4238,
		geo_uncertainty = NA,
		geo_source = NA,
		geo_from_source = FALSE,
		treatment = paste(r1[["Planting_window"]], r1[["Varieties"]], sep = "_"),
		variety = r1[["Varieties"]],
		planting_date = as.character(as.Date(pdate1, format = "%d/%m/%Y")),
		plant_height = as.numeric(r1[["Plant_Height_cm_At_V8"]]),
		LAI = as.numeric(r1[["LAI_At_V8"]]),
		frac_int_radiation = (as.numeric(r1[["PAR_A_At_V8"]]) - as.numeric(r1[["PAR_B_At_V8"]])) / as.numeric(r1[["PAR_A_At_V8"]]),
		anthesis_days = NA,
		tassling_days = as.numeric(r1[["Date_to_50_percent_Tasseling"]]),
		silking_days = as.numeric(r1[["Date_of_50_percent_Silking"]]),
		maturity_days = as.numeric(r1[["Days_to_95_percent_physiological_maturity"]]),
		dmy_leaves = as.numeric(r1[["leaves_weight_g_per_m2"]]) * 10,
		dmy_stems = as.numeric(r1[["stem_weight_g_per_m2"]]) * 10,
		dmy_total = as.numeric(r1[["Total_dry_matter_kg_per_ha"]]),
		harvest_index = as.numeric(r1[["HI_ha"]]),
		yield = as.numeric(r1[["Grain_yield_kg_per_ha"]]),
		yield_moisture = as.numeric(r1[["Grains_moisture_percent"]])
	)

	## TOFA
	d2 <- data.frame(
		plot_id = as.character(r2[["Plot_no"]]),
		country = "Nigeria",
		adm1 = "Kano",
		location = "Tofa",
		latitude = 11.9957,
		longitude = 8.3107,
		geo_uncertainty = 14992,
		geo_source = "GADM 4.1, adm2",
		geo_from_source = FALSE,
		treatment = paste(r2[["Planting_window"]], r2[["Varieties"]], sep = "_"),
		variety = r2[["Varieties"]],
		planting_date = as.character(as.Date(r2[["Date_of_planting"]], format = "%d/%m/%Y")),
		plant_height = as.numeric(r2[["Plant_Height_cm_At_V8"]]),
		LAI = as.numeric(r2[["LAI_At_V8"]]),
		frac_int_radiation = (as.numeric(r2[["PAR_A_At_V8"]]) - as.numeric(r2[["PAR_B_At_V8"]])) / as.numeric(r2[["PAR_A_At_V8"]]),
		anthesis_days = NA,
		tassling_days = as.numeric(r2[["Date_of_50_percent_Tasseling"]]),
		silking_days = as.numeric(r2[["Date_of_50_percent_Silking"]]),
		maturity_days = as.numeric(r2[["Days_to_95_percent_physiological_maturity"]]),
		dmy_leaves = as.numeric(r2[["leaves_weight_g_per_m2"]]) * 10,
		dmy_stems = as.numeric(r2[["stem_weight_g_per_m2"]]) * 10,
		dmy_total = as.numeric(r2[["Total_dry_matter_g_per_ha"]]),
		harvest_index = as.numeric(r2[["HI"]]),
		yield = as.numeric(r2[["Grain_yield_kg_per_ha"]]),
		yield_moisture = as.numeric(r2[["Grains_moisture_percent"]])
	)

	## Tudun Wada
	pdate3 <- carobiner::replace_values(r3$Date_of_planting,
		c("7/5/2023", "7/12/2023"), c("05/07/2023", "12/07/2023"))
	d3 <- data.frame(
		plot_id = as.character(r3[["Plot_no"]]),
		country = "Nigeria",
		adm1 = "Kano",
		location = "Tudun Wada",
		latitude = 11.2511,
		longitude = 8.5570,
		geo_uncertainty = 39135,
		geo_source = "GADM 4.1, adm2",
		geo_from_source = FALSE,
		treatment = paste(r3[["Planting_window"]], r3[["Varieties"]], sep = "_"),
		variety = r3[["Varieties"]],
		planting_date = as.character(as.Date(pdate3, format = "%d/%m/%Y")),
		plant_height = as.numeric(r3[["Plant_Height_cm_At_V8"]]),
		LAI = as.numeric(r3[["LAI_At_V8"]]),
		frac_int_radiation = (as.numeric(r3[["PAR_A_At_V8"]]) - as.numeric(r3[["PAR_B_At_V8"]])) / as.numeric(r3[["PAR_A_At_V8"]]),
		anthesis_days = as.numeric(r3[["Days_to_50_percent_anthesis"]]),
		tassling_days = NA,
		silking_days = as.numeric(r3[["Days_to_50_percent_Silking"]]),
		maturity_days = as.numeric(r3[["Days_to_95_percent_physiological_maturity"]]),
		dmy_leaves = as.numeric(r3[["leaves_weight_g_per_m2"]]) * 10,
		dmy_stems = as.numeric(r3[["stem_weight_g_per_m2"]]) * 10,
		dmy_total = as.numeric(r3[["Total_dry_matter_g_per_ha"]]),
		harvest_index = as.numeric(r3[["HI_ha"]]),
		yield = as.numeric(r3[["Grain_yield_kg_per_ha"]]),
		yield_moisture = as.numeric(r3[["Grains_moisture_percent"]])
	)

	d <- rbind(d1, d2, d3)

	d$LAI[d$LAI > 20] <- NA
	d$frac_int_radiation[d$frac_int_radiation < 0] <- NA
	d$crop <- "maize"
	d$is_survey <- FALSE
	d$on_farm <- FALSE
	d$yield_part <- "grain"
	d$trial_id <- as.character(as.integer(as.factor(d$location)))

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}



