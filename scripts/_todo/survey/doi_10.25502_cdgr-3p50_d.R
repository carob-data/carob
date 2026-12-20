# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# main_crop_code: numeric code of main crop grown on plot (checked crop, crop_rotation)
# crop_rotation_used: whether crop rotation was practiced on the plot, logical (checked crop_rotation)
# minimum_tillage: whether zero or minimum tillage was practiced on the plot, logical (checked land_prep_method)
# soil_depth_class: perceived soil depth class (shallow, medium, deep) (checked soil_depth, soil_quality)

carob_script <- function(path) {

"Household Survey data in major soybean growing districts in Malawi – 2016/17

It is widely recognized that female farmers have considerably less access to productive assets and support services than male farmers. There is limited evidence of gender gaps in technology adoption and agricultural productivity after accounting for the differential access to factors of production between males and females. This study investigates the gender differences in the adoption of improved technologies and agricultural productivity in Malawi using nationally representative data collected from 1600 households and 5238 plots. We used a multivariate probit model to analyze the gender differences in the adoption of improved technologies, including intercropping, use of improved varieties, crop rotation and residue retention, manure use, and minimum tillage. To analyze gender differences in agricultural productivity, we used an exogenous switching regression (ESR) model and re-centered influence function decomposition. We found that female plot managers were more likely to adopt intercropping and minimum tillage but less likely to adopt crop rotation and use improved varieties than male plot managers. The ESR model estimation results showed that female-managed plots were 14.6–23.1% less productive than male- managed plots. The gender productivity gaps also indicated that female plot managers had an 8.2% endowment advantage but a 23.1% structural disadvantage than male plot managers. The importance of structural effects in accounting for the gender productivity gap highlights the need for policies and agricultural development programs that consider the underlying factors shaping gender productivity gaps rather than focusing solely on agricultural production factors.
"

	issues <- "
	Main_crop contains 26 undocumented numeric codes (no value labels); kept as main_crop_code rather than guessed.
	Plot yield in kg/ha and crop names are absent from the file; only monetary crop_value (MWK/ha) is reported.
	Fertilizer product is unstated so elemental N/P/K rates cannot be computed; fertilizer_amount reaches 10,000 kg/ha (kept as reported).
	Village coordinates are missing (323 villages); district GADM centroids used (geo_uncertainty 36-107 km) — author should georeference villages via Google Maps.
	Plot_managerSexNew and Marital_stat are 0/1 with no legend in the codebook; age_manger and Agehh2 are all NA.
	"

	notes <- "
	Plot-level household survey across 6 soybean-growing districts of Malawi (1,608 households, 5,277 plots), 2016/17 season; Tufa et al. (2022), doi:10.1016/j.worlddev.2022.106027.
	District recovered from mutually exclusive dummies matching District_Malawi and mapped to GADM v4.1 adm1; Village_Malawi placed in location.
	TLcrop_value_plot105_ha_w mapped to crop_value (MWK/ha); Qty_fertilizer_per mapped to fertilizer_amount (kg/ha, product unstated).
	Perceived soil fertility, soil depth, and slope dummies combined into soil_quality, soil_depth_class, and land_form.
	District centroids and radii from GADM v4.1 adm1 used because the 323 villages lack coordinates in the file.
	Missing: Crop names, yield, yield_part, planting/harvest day, coordinates, and fertilizer nutrient composition are unavailable.
	Not processed: Unlabeled 0/1 demographics and plot-control codes (Plot_managerSexNew, Marital_stat, Mar_system, Plot_manager, Decision_gender, Plot_owner, Joint_decision, owner_managedplot).
	Not processed: Empty age columns (age_manger, Agehh2), household crop flags (soybeanBI, maize_cbeansInt, TabaccoDummy), and extension/social-network/asset/expenditure columns.
	Not processed: Log-transformed duplicates (LNTLcrop_value_plot105_ha_w, lnVAsset_adult, lnTValue_asset_percap, lnper_cap_exp) and extension admin codes (EPA_Malawi, Section_Malawi).
	Not processed: data_dictionary.csv: codebook, not an observation table.
	"

	uri <- "doi:10.25502/cdgr-3p50/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "doi:10.1016/j.worlddev.2022.106027",
		project = "Making high quality soybean seeds accessible to smallholder farmers in Malawi",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "crop_value",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 55,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "gender_data_final.csv"]

	# Plot-level household survey table (5,277 plots across 1,608 households)
	r1 <- utils::read.csv(f1, check.names=FALSE, na.strings=c("", "NA"))

	adm1 <- rep(NA_character_, nrow(r1))
	adm1[r1$Lilongwe == 1] <- "Lilongwe"
	adm1[r1$Mchinji == 1] <- "Mchinji"
	adm1[r1$Dedza == 1] <- "Dedza"
	adm1[r1$Ntchisi == 1] <- "Ntchisi"
	adm1[r1$Kasungu == 1] <- "Kasungu"
	adm1[r1$Mzimba == 1] <- "Mzimba"

	soil_qual <- rep(NA_character_, nrow(r1))
	soil_qual[r1$Poorfertility == 1] <- "poor"
	soil_qual[r1$Mfertile == 1] <- "medium"
	soil_qual[r1$Vfertile == 1] <- "very fertile"

	soil_dep <- rep(NA_character_, nrow(r1))
	soil_dep[r1$shallowsoil == 1] <- "shallow"
	soil_dep[r1$Mdeepsoil == 1] <- "medium"
	soil_dep[r1$deepsoil == 1] <- "deep"

	lform <- rep(NA_character_, nrow(r1))
	lform[r1$Slope_flat == 1] <- "flat"
	lform[r1$Slope_medium == 1] <- "medium slope"
	lform[r1$Slope_steep == 1] <- "steep slope"

	d1 <- data.frame(
		hhid = as.character(r1$Household_malawi),
		plot_id = as.character(r1$ID),
		trial_id = as.character(r1$ID),
		country = "Malawi",
		adm1 = adm1,
		location = carobiner::fix_name(trimws(as.character(r1$Village_Malawi)), "title"),
		survey_year = 2017L,
		interview_date = "2017",
		# 2016/17 cropping season stated in title and data dictionary
		planting_date = "2016",
		field_size = as.numeric(r1$AREA),
		main_crop_code = as.character(r1$Main_crop),
		variety_type = ifelse(r1$improved_seed == 1, "improved", ifelse(r1$improved_seed == 0, "local", NA_character_)),
		intercropped = ifelse(r1$Intercropping == 1, TRUE, ifelse(r1$Intercropping == 0, FALSE, NA)),
		crop_rotation_used = ifelse(r1$Crop_rotation == 1, TRUE, ifelse(r1$Crop_rotation == 0, FALSE, NA)),
		residue_prevcrop_used = ifelse(r1$Residue == 1, TRUE, ifelse(r1$Residue == 0, FALSE, NA)),
		minimum_tillage = ifelse(r1$Zero_min == 1, TRUE, ifelse(r1$Zero_min == 0, FALSE, NA)),
		OM_used = ifelse(r1$Manure_app == 1, TRUE, ifelse(r1$Manure_app == 0, FALSE, NA)),
		fertilizer_used = ifelse(!is.na(r1$Qty_fertilizer_per), r1$Qty_fertilizer_per > 0, NA),
		fertilizer_amount = as.numeric(r1$Qty_fertilizer_per),
		plot_labour = as.numeric(r1$totallabor),
		crop_value = as.numeric(r1$TLcrop_value_plot105_ha_w),
		currency = "MWK",
		soil_quality = soil_qual,
		soil_depth_class = soil_dep,
		land_form = lform,
		hh_size = as.numeric(r1$HH_size),
		TLU = as.numeric(r1$TLU),
		occupation = ifelse(r1$Main_occu == 1, "farming", ifelse(r1$Main_occu == 0, "other", NA_character_)),
		cooperative_member = ifelse(r1$Member_org == 1, TRUE, ifelse(r1$Member_org == 0, FALSE, NA)),
		credit_access = ifelse(r1$credit_access == 1, TRUE, ifelse(r1$credit_access == 0, FALSE, NA)),
		market_timeto = as.numeric(r1$Dst_districtmrkt)
	)
	stopifnot(!anyDuplicated(d1$plot_id), !anyDuplicated(d1$trial_id))

	# District centroids and max-distance radii derived from GADM v4.1 adm1 (Malawi)
	geo <- data.frame(
		adm1 = c("Lilongwe", "Mchinji", "Dedza", "Ntchisi", "Kasungu", "Mzimba"),
		longitude = c(33.7351, 33.0230, 34.2815, 33.8971, 33.4839, 33.5728),
		latitude = c(-14.0434, -13.7783, -14.0130, -13.2739, -12.9756, -11.8494),
		geo_uncertainty = c(72537, 59801, 86848, 35647, 73979, 106740),
		geo_source = "GADM 4.1, adm1"
	)

	d <- merge(d1, geo, by="adm1", all.x=TRUE, sort=FALSE)
	stopifnot(nrow(d) == nrow(d1), !anyNA(d$latitude))
	d$geo_from_source <- FALSE
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
