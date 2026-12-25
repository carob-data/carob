# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# plot_manager_sex: sex of the manager of the plot
# owner_managed: is the plot managed by its owner?
# crop_rotation_used: is crop rotation practiced on the plot?
# minimum_tillage: was zero or minimum tillage used on the plot?
# soil_depth_class: soil depth according to the farmer (shallow, medium, deep)
# assets_value: value of the household assets per person (MWK)
# expenditure: household expenditure per person (MWK)

carob_script <- function(path) {

"Household Survey data in major soybean growing districts in Malawi – 2016/17

It is widely recognized that female farmers have considerably less access to productive assets and support services than male farmers. There is limited evidence of gender gaps in technology adoption and agricultural productivity after accounting for the differential access to factors of production between males and females. This study investigates the gender differences in the adoption of improved technologies and agricultural productivity in Malawi using nationally representative data collected from 1600 households and 5238 plots. We used a multivariate probit model to analyze the gender differences in the adoption of improved technologies, including intercropping, use of improved varieties, crop rotation and residue retention, manure use, and minimum tillage. To analyze gender differences in agricultural productivity, we used an exogenous switching regression (ESR) model and re-centered influence function decomposition. We found that female plot managers were more likely to adopt intercropping and minimum tillage but less likely to adopt crop rotation and use improved varieties than male plot managers. The ESR model estimation results showed that female-managed plots were 14.6–23.1% less productive than male- managed plots. The gender productivity gaps also indicated that female plot managers had an 8.2% endowment advantage but a 23.1% structural disadvantage than male plot managers. The importance of structural effects in accounting for the gender productivity gap highlights the need for policies and agricultural development programs that consider the underlying factors shaping gender productivity gaps rather than focusing solely on agricultural production factors.
"

issues <- "
	There is no yield. The value of the production per ha (crop_value) is the only output of the plots.
	Main_crop has codes without labels. 677 plots with other crops (21 codes), and one without a code, were left out; ask IITA for the labels.
	The dataset doi:10.17632/vt27p9vs9k on Mendeley Data may have soybean yields of the same survey; not yet checked.
	The coordinates are those of the districts, because villages only have a code.
"

notes <- "
	Each row is a plot. The crop is the main crop of the plot.
	Four codes of Main_crop could be identified. Code 22 is tobacco: the same plots as TabaccoDummy.
	Code 1 is soybean: soybeanBI is 1 in 1207 of the 1209 plots. Code 2 is maize: only these plots have maize_cbeansInt.
	Code 3 is groundnut: 16.1% of the plots, as in table 1 of the paper (soybean 22.9% and tobacco 2.4% are also the same).
	The dummies for soybean and maize with beans are for the plot, although the dictionary says household for soybean.
	For intercropped plots crop_value is for all crops together. The intercrops are only known for soybean and common bean.
	crop_value was winsorized by the authors: 53 of the 5277 plots have the lowest (608) and 53 the highest value (366562 MWK/ha).
	Plot_managerSexNew 1 is female and Marital_stat 1 is married; the shares are the same as in the paper.
	Fertilizer rates above 2000 kg/ha were not used. The products are not given, so that N, P and K are only known if 0.
	Labour per ha was not computed for plots smaller than 0.02 ha.
	The season is 2016/17: the year of planting is the start of the season, and the year of harvest its end.
	The date of the interviews is not given.
	NOT PROCESSED
	Mar_system, Plot_manager, Decision_gender, Plot_owner: codes without labels
	Numb_trader, Trader_outside, Gov_support, Relative_rely and similar: social networks
	Joint_decision; VAsset_adult; the columns with logarithms; age_manger and Agehh2 (empty)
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
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 70
	)

	f1 <- ff[basename(ff) == "gender_data_final.csv"]

	r1 <- read.csv(f1, na.strings=c("", "NA"))

	# unlabelled codes; see notes
	crop <- c("soybean", "maize", "groundnut", "tobacco")[match(r1$Main_crop, c(1, 2, 3, 22))]
	intercropped <- r1$Intercropping == 1
	soy <- crop %in% c("maize", "groundnut") & r1$soybeanBI == 1
	bean <- r1$maize_cbeansInt %in% 1
	intercrops <- ifelse(soy & bean, "common bean;soybean", ifelse(soy, "soybean", ifelse(bean, "common bean", NA)))

	fert <- ifelse(r1$Qty_fertilizer_per > 2000, NA, r1$Qty_fertilizer_per)
	nutrient <- ifelse(r1$Qty_fertilizer_per == 0, 0, NA)

	d1 <- data.frame(
		hhid = as.character(r1$Household_malawi),
		plot_id = as.character(r1$ID),
		country = "Malawi",
		adm1 = c("Lilongwe", "Mchinji", "Kasungu", "Dedza", "Ntchisi", "Mzimba")[r1$District_Malawi],
		location = paste("village", r1$Village_Malawi),
		planting_date = "2016",
		harvest_date = "2017",
		crop = crop,
		field_size = r1$AREA,
		variety_type = ifelse(r1$improved_seed == 1, "improved", "local"),
		intercropped = intercropped,
		intercrops = ifelse(intercropped, intercrops, NA),
		crop_rotation_used = r1$Crop_rotation == 1,
		residue_prevcrop_used = r1$Residue == 1,
		minimum_tillage = r1$Zero_min == 1,
		OM_used = r1$Manure_app == 1,
		fertilizer_used = r1$Qty_fertilizer_per > 0,
		fertilizer_amount = fert,
		N_fertilizer = nutrient,
		P_fertilizer = nutrient,
		K_fertilizer = nutrient,
		# person-days for the plot, and per ha
		plot_labour = r1$totallabor,
		labour = ifelse(r1$AREA < 0.02, NA, r1$totallabor / r1$AREA),
		crop_value = r1$TLcrop_value_plot105_ha_w,
		currency = "MWK",
		soil_quality = ifelse(r1$Poorfertility == 1, "poor", ifelse(r1$Mfertile == 1, "medium", ifelse(r1$Vfertile == 1, "very fertile", NA))),
		soil_depth_class = ifelse(r1$shallowsoil == 1, "shallow", ifelse(r1$Mdeepsoil == 1, "medium", ifelse(r1$deepsoil == 1, "deep", NA))),
		land_form = ifelse(r1$Slope_flat == 1, "flat", ifelse(r1$Slope_medium == 1, "medium slope", ifelse(r1$Slope_steep == 1, "steep slope", NA))),
		plot_manager_sex = ifelse(r1$Plot_managerSexNew == 1, "female", "male"),
		owner_managed = r1$owner_managedplot == 1,
		hh_size = r1$HH_size,
		TLU = r1$TLU,
		occupation = ifelse(r1$Main_occu == 1, "farming", "other"),
		cooperative_member = r1$Member_org == 1,
		credit_access = r1$credit_access == 1,
		extension_visits = r1$Ext_contact,
		assets_value = r1$TValue_asset_percap,
		expenditure = r1$per_cap_exp,
		# minutes of walking
		market_timeto = r1$Dst_districtmrkt
	)
	stopifnot(!anyDuplicated(d1$plot_id))
	d1 <- d1[!is.na(d1$crop), ]

	# centroid and radius of the districts
	geo <- data.frame(
		adm1 = c("Lilongwe", "Mchinji", "Dedza", "Ntchisi", "Kasungu", "Mzimba"),
		longitude = c(33.7351, 33.0230, 34.2815, 33.8971, 33.4839, 33.5728),
		latitude = c(-14.0434, -13.7783, -14.0130, -13.2739, -12.9756, -11.8494),
		geo_uncertainty = c(72537, 59801, 86848, 35647, 73979, 106740),
		geo_source = "GADM 4.1, adm1",
		geo_from_source = FALSE
	)

	d <- merge(d1, geo, by="adm1", all.x=TRUE)

	# the household is the unit of the survey
	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
