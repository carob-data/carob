# R script for "carob"
# license: GPL (>=3)

## REJECTED
# Duplicate of doi:10.7910/DVN/28557 (Malawi Africa RISING baseline survey). The documentation of this dataset
# says that arHhData.dta was processed from the raw data in 28557, and all 1,138 households are in 28557.
# This dataset has household totals of the plot level data that are processed in 28557.
# This script also has errors that were not fixed: the soil data are from a table in a paper (averaged over 0 to 120 cm,
# and assigned to the wrong sites) and were joined to all households, and many village coordinates are far outside
# the Dedza and Ntcheu districts.

carob_script <- function(path) {

"
Replication Data for: Trade-Offs and Synergies Between Yield, Labor, Profit, and Risk in Malawian Maize-Based Cropping Systems

As part of an IFPRI-led study, raw and partially processed secondary data have been harmonized and analyzed to examine the ex-ante effects of different legume and fertilizer practices on cropping systems indicators for maize-based smallholder farmers in the Golomoti Extension Planning Area of central Malawi. The current dataset contains the data files and code needed to replicate the results presented in the publication 'Trade-Offs and Synergies Between Yield, Labor, Profit, and Risk in Malawian Maize-Based Cropping Systems.'  Household survey data collected as part of the Africa Research In Sustainable Intensification for the Next Generation (Africa RISING) program, along with secondary data from journal articles and the Malawian Agricultural Market Information System, as well as other biophysical and economic data have been harmonized and analyzed using Stata. Stata do files have been created for data processing and analysis as noted in the 'Documentation' file included in this study. 

This work was undertaken as part of, and funded by, the CGIAR Research Program on Policies, Institutions, and Markets (PIM) led by the International Food Policy Research Institute (IFPRI). PIM is in turn supported by the CGIAR Fund donors. The HarvestChoice Project, funded by the Bill and Melinda Gates Foundation, also funded this study. The United States Agency for International Development funded the collection of the household survey data, as part of the Africa RISING program.
"

issues <- "
	NPK fertilizer grade is not specified; N/P/K_fertilizer are computed only for plots with zero NPK (urea only or no fertilizer).
	One groundnut record (hhid 2094557106) has area 0.00005 ha and yield 7,000,000 kg/ha; kept as reported.
	The exact planting year (2012-2013 vs 2013-2014 season) is not distinguished per plot in arHhData.dta; set to '2013'.
"

notes <- "
	Village/EPA coordinates were assigned externally (geo_from_source = FALSE) because household GPS coordinates are not included.
	Soil properties from cropMod.xlsx (sheet 'soil', Bray P) are averaged by EPA (adm3) and joined to matching households; soil_P method is recorded in var_meta.
	mulch_1 and mulch_2 are 0/1 indicators and are mapped to mulch_type ('unknown'/'none') rather than numeric mulch weight.
	NOT PROCESSED: amisPrices.xls, inflationWDI.xls, cropPrices.dta, fert.dta, seed.dta, wage.dta, aglab.dta, arHhIncom.dta, and APSIM simulation sheets in cropMod.xlsx.
"

	uri <- "doi:10.7910/DVN/ILVSXJ"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "IFPRI",
		publication = NA,
		project = "Africa RISING",
		carob_date = "2025-10-05",
		carob_effort = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = "Cedric Ngakou",
		carob_completion = 65
	)

	f2 <- ff[basename(ff) == "cropMod.xlsx"]
	f3 <- ff[basename(ff) == "arHhData.dta"]

	r2 <- carobiner::read.excel(f2, sheet = "soil")
	r3 <- carobiner::read.dta(f3, FALSE)

	# Soil profile means by EPA from cropMod.xlsx
	names(r2) <- r2[1, ]
	r2 <- r2[-c(grep("Data collected", r2[, 1]):nrow(r2)), ]
	r2 <- r2[-1, ]
	rec <- seq_len(nrow(r2))
	d1 <- data.frame(
		adm3 = ifelse(rec <= 7, "Linthipe", ifelse(rec <= 11, "Kandeu", "Golomoti")),
		soil_pH = as.numeric(r2$pH),
		soil_P = as.numeric(r2$`Bray P (ppm)`),
		soil_sand = as.numeric(r2$`% sand`),
		soil_silt = as.numeric(r2$`% silt`),
		soil_clay = as.numeric(r2$`% Clay`),
		soil_C_total = as.numeric(r2$`% C`),
		soil_N = as.numeric(r2$`% N`) * 10000 # % -> mg/kg
	)
	d1 <- aggregate(cbind(soil_pH, soil_P, soil_sand, soil_silt, soil_clay, soil_C_total, soil_N) ~ adm3, data = d1, FUN = mean)
	soilmeta <- data.frame(variable = "soil_P", method = "Bray")

	# Household crop data (arHhData.dta)
	rm <- r3[grepl("1", r3$maize), ]
	om1 <- ifelse(rm$manure_tot1_ha == 0, rm$otherorganic_tot1_ha, rm$manure_tot1_ha)
	om2 <- ifelse(rm$manure_tot2_ha == 0, rm$otherorganic_tot2_ha, rm$manure_tot2_ha)
	has_mulch <- (rm$mulch_1 == 1) | (rm$mulch_2 == 1)
	d2 <- data.frame(
		hhid = as.character(rm$hhid),
		adm2 = as.numeric(rm$a1),
		adm3 = as.numeric(rm$a2),
		location = as.numeric(rm$a3),
		site = as.numeric(rm$a4),
		rain = as.numeric(rm$rain_epa),
		temp = as.numeric(rm$temp_epa) / 10,
		farmland = as.numeric(rm$land_size),
		cropland = as.numeric(rm$area_ha_tot),
		TLU = as.numeric(rm$TLU_total),
		OM_amount = rowMeans(cbind(om1, om2), na.rm = TRUE),
		mulch_type = ifelse(is.na(has_mulch), NA_character_, ifelse(has_mulch, "unknown", "none")),
		fertilizer_amount = as.numeric(rm$fertilizer_tot_ha),
		fertilizer_cost = as.numeric(rm$fert_value_ha),
		field_size_maize = as.numeric(rm$maize_area_ha),
		yield_maize = as.numeric(rm$maize_yield),
		seed_rate_maize = as.numeric(rm$maize_seed_ha),
		plot_labour_maize = as.numeric(rm$maize_labor_ha),
		residue_prevcrop_maize = as.numeric(rm$maize_res_left_ha),
		residue_prevcrop_burnt_maize = as.numeric(rm$maize_res_burn_ha),
		urea_maize = as.numeric(rm$maize_urea_ha),
		npk_maize = as.numeric(rm$maize_npk_ha),
		field_size_groundnut = as.numeric(rm$groundnut_area_ha),
		yield_groundnut = as.numeric(rm$groundnut_yield),
		seed_rate_groundnut = as.numeric(rm$groundnut_seed_ha),
		plot_labour_groundnut = as.numeric(rm$groundnut_labor_ha),
		residue_prevcrop_groundnut = as.numeric(rm$groundnut_res_left_ha),
		residue_prevcrop_burnt_groundnut = as.numeric(rm$groundnut_res_burn_ha),
		urea_groundnut = as.numeric(rm$groundnut_urea_ha),
		npk_groundnut = as.numeric(rm$groundnut_npk_ha),
		field_size_soybean = as.numeric(rm$soya_area_ha),
		yield_soybean = as.numeric(rm$soya_yield),
		seed_rate_soybean = as.numeric(rm$soya_seed_ha),
		plot_labour_soybean = as.numeric(rm$soya_labor_ha),
		residue_prevcrop_soybean = as.numeric(rm$soya_res_left_ha),
		residue_prevcrop_burnt_soybean = as.numeric(rm$soya_res_burn_ha),
		urea_soybean = as.numeric(rm$soya_urea_ha),
		npk_soybean = as.numeric(rm$soya_npk_ha),
		field_size_cowpea = as.numeric(rm$cowpea_area_ha),
		yield_cowpea = as.numeric(rm$cowpea_yield),
		seed_rate_cowpea = as.numeric(rm$cowpea_seed_ha),
		plot_labour_cowpea = as.numeric(rm$cowpea_labor_ha),
		residue_prevcrop_cowpea = as.numeric(rm$cowpea_res_left_ha),
		residue_prevcrop_burnt_cowpea = as.numeric(rm$cowpea_res_burn_ha),
		urea_cowpea = as.numeric(rm$cowpea_urea_ha),
		npk_cowpea = as.numeric(rm$cowpea_npk_ha),
		field_size_bean = as.numeric(rm$bean_area_ha),
		yield_bean = as.numeric(rm$bean_yield),
		seed_rate_bean = as.numeric(rm$bean_seed_ha),
		plot_labour_bean = as.numeric(rm$bean_labor_ha),
		residue_prevcrop_bean = as.numeric(rm$bean_res_left_ha),
		residue_prevcrop_burnt_bean = as.numeric(rm$bean_res_burn_ha),
		urea_bean = as.numeric(rm$bean_urea_ha),
		npk_bean = as.numeric(rm$bean_npk_ha),
		intercrops = gsub("^;|;$", "", paste(
			ifelse(!is.na(rm$bean_yield), "common bean", ""),
			ifelse(!is.na(rm$cowpea_yield), "cowpea", ""),
			ifelse(!is.na(rm$groundnut_yield), "groundnut", ""),
			sep = ";"
		))
	)
	d2$OM_amount[is.nan(d2$OM_amount)] <- NA

	dd <- reshape(
		d2,
		varying = list(
			c("yield_maize", "yield_groundnut", "yield_cowpea", "yield_bean", "yield_soybean"),
			c("seed_rate_maize", "seed_rate_groundnut", "seed_rate_cowpea", "seed_rate_bean", "seed_rate_soybean"),
			c("plot_labour_maize", "plot_labour_groundnut", "plot_labour_cowpea", "plot_labour_bean", "plot_labour_soybean"),
			c("residue_prevcrop_maize", "residue_prevcrop_groundnut", "residue_prevcrop_cowpea", "residue_prevcrop_bean", "residue_prevcrop_soybean"),
			c("residue_prevcrop_burnt_maize", "residue_prevcrop_burnt_groundnut", "residue_prevcrop_burnt_cowpea", "residue_prevcrop_burnt_bean", "residue_prevcrop_burnt_soybean"),
			c("urea_maize", "urea_groundnut", "urea_cowpea", "urea_bean", "urea_soybean"),
			c("npk_maize", "npk_groundnut", "npk_cowpea", "npk_bean", "npk_soybean"),
			c("field_size_maize", "field_size_groundnut", "field_size_cowpea", "field_size_bean", "field_size_soybean")
		),
		v.names = c("yield", "seed_rate", "plot_labour", "residue_prevcrop", "residue_prevcrop_burnt", "urea", "NPK_amount", "field_size"),
		times = c("maize", "groundnut", "cowpea", "common bean", "soybean"),
		timevar = "crop",
		direction = "long"
	)
	dd$id <- NULL
	dd <- dd[!is.na(dd$yield), ]
	dd$residue_prevcrop_used <- !is.na(dd$residue_prevcrop) & dd$residue_prevcrop != 0
	dd$previous_crop_burnt <- !is.na(dd$residue_prevcrop_burnt) & dd$residue_prevcrop_burnt > 0
	dd$residue_prevcrop_burnt <- NULL

	dd$intercrops <- ifelse(dd$crop == "groundnut", gsub("groundnut", "maize", dd$intercrops),
	                 ifelse(dd$crop == "cowpea", gsub("cowpea", "maize", dd$intercrops),
	                 ifelse(dd$crop == "common bean", gsub("common bean", "maize", dd$intercrops), dd$intercrops)))
	dd$intercrops <- gsub(";+", ";", dd$intercrops)
	dd$intercrops <- gsub("^;|;$", "", dd$intercrops)
	dd$intercrops[dd$intercrops == "" | is.na(dd$intercrops)] <- "none"

	# Decode geography codes
	dd$adm2 <- c("Dedza", "Ntcheu")[dd$adm2 - 207]
	dd$adm3 <- c("Golomoti", "Linthipe", "Kandeu", "Nsipe", "Mtakataka", "Lobi")[dd$adm3]
	dd$location <- c("Golomoti Centre", "Mposa", "Kampanje", "Mpamadzi", "Mwalaoyera", "Thete", "Mtakataka Center", "Sitolo")[dd$location]
	dd$site <- c(
		"Kalumo", "Msamala", "Pitala", "Wilson", "Chibwana", "Mbidze", "Mkuwazi", "Ng'anjo", "Phwere", "Katsese",
		"Kampanje I", "Kampanje II", NA, NA, "Kazputa", "Dauka", "Gonthi", "Khomba", "Selemani",
		"Mitchi", "Amosi", "Champiti", "Gwauye", "Hiwa", "Malinda", "Njolomole", "Mtambalika", "Ngaipite", "Nzililongwe",
		"Fwalikire", "Chidzondo", "Kakhome", "Kautsile", "Kudoole", "Chikawola", "Manyika", "Tseka", "Kambadya", "Majawa",
		"Sitolo", "Zaunda", "Chilumo", "Chimwala", "Sanjani", "Jingo", "Hauya", "Kahowela", "Mnkhwani", "Mnkhwani II",
		"Pendanyama", "Chizuzu I", "Kabinda II", "Gogo", "Maphiri", "Mafuko", "Chimbwala", "Mambewe"
	)[dd$site - 10]

	geo <- data.frame(
		site = c("Msamala", "Pitala", "Wilson", "Chibwana", "Mbidze", "Mkuwazi", "Ng'anjo", "Kampanje I", "Kampanje II", "Gonthi", "Khomba", "Selemani", "Champiti", "Malinda", "Njolomole", "Mtambalika", "Kakhome", "Tseka", "Majawa", "Sitolo", "Chimwala", "Sanjani", "Hauya", "Gogo", "Mafuko", "Chimbwala"),
		longitude = c(34.324, 34.754, 34.9919, 35.458, 34.866, 34.250, 34.0625, 34.589, 34.589, 33.479, 33.609, 34.635, 34.646, 35.0944, 34.928, 34.637, 33.339, 34.868, 35.0548, 35.460, 35.182, 34.822, 34.6101, 35.158, 33.8003, 33.826),
		latitude = c(-13.240, -14.744, -15.7978, -16.0194, -16.515, -11.680, -11.326, -14.604, -14.604, -13.0409, -13.941, -14.8217, -14.822, -15.845, -15.681, -14.816, -13.245, -14.965, -15.817, -16.0353, -14.6367, -14.687, -15.2197, -15.604, -11.498, -14.0135)
	)
	geo_add <- data.frame(
		location = c("Golomoti Centre", "Kampanje", "Sitolo", "Mposa", "Thete", "Mtakataka Center", "Mpamadzi", "Mwalaoyera"),
		lon = c(34.5916, 34.589, 35.4609, 35.5429, 34.078, 34.5126, 35.07274, 34.868),
		lat = c(-14.428, -14.6046, -16.035, -15.139, -14.313, -14.216, -14.2184, -14.045)
	)

	d <- merge(dd, geo, by = "site", all.x = TRUE)
	d <- merge(d, geo_add, by = "location", all.x = TRUE)
	d$longitude[is.na(d$longitude)] <- d$lon[is.na(d$longitude)]
	d$latitude[is.na(d$latitude)] <- d$lat[is.na(d$latitude)]
	d$lon <- d$lat <- NULL

	d <- merge(d, d1, by = "adm3", all.x = TRUE)

	# Compute elemental NPK where NPK_amount == 0 (urea grade 46% N)
	d$N_fertilizer <- ifelse(!is.na(d$NPK_amount) & d$NPK_amount == 0, d$urea * 0.46, NA_real_)
	d$P_fertilizer <- ifelse(!is.na(d$NPK_amount) & d$NPK_amount == 0, 0, NA_real_)
	d$K_fertilizer <- ifelse(!is.na(d$NPK_amount) & d$NPK_amount == 0, 0, NA_real_)
	d$urea <- d$NPK_amount <- NULL

	d$country <- "Malawi"
	d$currency <- "MWK"
	d$planting_date <- "2013"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$geo_from_source <- FALSE
	d$yield_part <- ifelse(d$crop == "maize", "grain", "seed")
	d$yield_isfresh <- NA
	d$trial_id <- paste(d$hhid, d$crop, sep = "_")

	carobiner::write_files(path, meta, d, var_meta = soilmeta, issues = issues, notes = notes)
}
