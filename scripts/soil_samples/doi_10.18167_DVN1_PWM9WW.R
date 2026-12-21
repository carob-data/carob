# R script for "carob"
# license: GPL (>=3)

## NOTES
# Soil (401 plots) and cacao leaf/yield (212 plots) files share identical plot IDs, coordinates, and regions for all 212 leaf plots, so they are merged by sample_id.
# Soil depth 0-30 cm and leaf sampling date March 2015 come from the dataset description.
# Soil N_tot (Kjeldahl, %) -> soil_N_total (mg/kg, * 10000); C_org (Walkley-Black, %) -> soil_SOC; P_avail (Olsen modified Dabin, ppm) -> soil_P; K, Ca, Mg, CEC are Metson pH 7 (cmol/kg); pH_water is 1:2.5; Fe, Mn, Cu, Zn are EDTA (ppm); B is hot water (ppm).
# Leaf N, P, K, Ca, Mg (%) -> mg/g (* 10); leaf Fe, Mn, B, Cu, Mo, Zn (ppm) -> mg/g (/ 1000).
# Produc is dry bean yield (kg/ha) estimated from pod counts (yield_isfresh = FALSE; moisture not reported).
# Cited paper N'Guessan et al. (2017, Imperial J. Interdiscip. Res. 3(6): 504-515) has no Crossref DOI.

## ISSUES
# soil_Zn reaches 376 mg/kg on one plot; kept as reported.
# 189 of 401 soil plots have no leaf or yield record (NA for yield, yield_part, and leaf nutrients).

## NOT PROCESSED
# C_N: derived ratio of already-mapped C_org and N_tot.
# CIV_Cacao_sols Nguessan.txt, CIV_Cacao_feuilles Nguessan.txt: variable/unit metadata descriptions, not data tables.

carob_script <- function(path) {

"
Dataset of soil and cacao leaf samples collected in all regions of Côte d'Ivoire

Data of chemical analysis of soil and cacao (Theobroma cacao L.) leaf samples collected in adult cacao plantations selected in all regions of Southern Côte d'Ivoire.

The soil and cacao (Theobroma cacao L.) leaf samples were collected in adult cacao plantations selected in all pedological units of all regions of Southern Côte d'Ivoire. Soil samples were taken in the 0-30 cm horizon at 1 m from the cacao trees. The soil samples were analysed for their clay content and chemical parameters; i‧e. pH, C, N, P, K, Ca, Mg, CEC, Al, Zn, B, Mo, Mn.
Leaf samples were collected in March 2015. The harvests for the year 2015 were estimated from pod counting.
Each sampled cacao plot was geolocated to be associated with the corresponding soil pedological unit. The information was further used to build a thematic map providing localised fertilizer recommendations for cacao cultivation (see N'Guessan et al., 2017).
"

	uri <- "doi:10.18167/DVN1/PWM9WW"
	group <- "soil_samples"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=7,
		data_organization = "CIRAD; OCP; CNRA",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = NA,
		response_vars = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_contributor = "Robert Hijmans",
		carob_date = "2026-12-13",
		carob_completion = 90,
		carob_effort = 0.1
	)

	f1 <- ff[basename(ff) == "CIV_Cacao_sols Nguessan.xlsx"]
	f2 <- ff[basename(ff) == "CIV_Cacao_feuilles Nguessan.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet="Feuil1", fix_names=TRUE)
	r2 <- carobiner::read.excel(f2, sheet="Feuil1", fix_names=TRUE)

	d1 <- data.frame(
		sample_id = as.character(r1$ID),
		longitude = as.numeric(r1$Lon),
		latitude = as.numeric(r1$Lat),
		location = trimws(as.character(r1$region)),
		country = "Côte d'Ivoire",
		crop = "cocoa",
		# Description: 0-30 cm horizon
		depth_top = 0,
		depth_bottom = 30,
		soil_clay = r1$Clay,
		soil_SOC = r1$C_org,
		# Kjeldahl total N: % -> mg/kg
		soil_N_total = r1$N_tot * 10000,
		soil_P = r1$P_avail,
		soil_K_exch = r1$K,
		soil_Ca_exch = r1$Ca,
		soil_Mg_exch = r1$Mg,
		soil_CEC = r1$CEC,
		soil_pH = r1$pH_water,
		soil_BS = r1$Satur,
		soil_Fe = r1$Fe,
		soil_Mn = r1$Mn,
		soil_Cu = r1$Cu,
		soil_Zn = r1$Zn,
		soil_B = r1$B
	)

	d2 <- data.frame(
		sample_id = as.character(r2$ID),
		# Description: leaf samples collected in March 2015
		date = "2015-03",
		yield = r2$Produc,
		yield_part = "seed",
		yield_isfresh = FALSE,
		# % -> mg/g
		leaf_N = r2$N * 10,
		leaf_P = r2$P * 10,
		leaf_K = r2$K * 10,
		leaf_Ca = r2$Ca * 10,
		leaf_Mg = r2$Mg * 10,
		# ppm (mg/kg) -> mg/g
		leaf_Fe = r2$Fe / 1000,
		leaf_Mn = r2$Mn / 1000,
		leaf_B = r2$B / 1000,
		leaf_Cu = r2$Cu / 1000,
		leaf_Mo = r2$Mo / 1000,
		leaf_Zn = r2$Zn / 1000
	)

	d <- merge(d1, d2, by="sample_id", all.x=TRUE)
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- TRUE

	soilmeta <- data.frame(
		variable = "soil_P",
		method = "Olsen-Dabin"
	)

	carobiner::write_files(path, meta, d, var_meta=soilmeta)
}
