# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# crop_area: area of the farm that was used for this crop (ha)
# hh_female: number of female household members of all ages
# hh_child_15: number of children in the household that are 15 years or younger
# ethnicity: ethnolinguistic group of the household
# farm_income_perc: share of the household income that comes from agriculture, %
# off_farm_income: income of the household from outside the farm; currency/year
# house_distance_min: walking distance from the house to the field in minutes
# n_equipment: number of types of farm equipment owned


carob_script <- function(path) {

"
Analysis of Household-Level Survey Data: Farm Characteristics and Resource Allocation in Laos PDR (2024)

Processed dataset from a household-level survey describing the main farm characteristics, production, and resource allocation in two municipalities.  The survey covers 300 farms across three districts (Kham, Moke, and Nonghet) in Xieng Khouang Province, collected between December 2023 and May 2024.
"

	issues <- "
	crop_area is approximate: it is unclear if the land use shares refer to managed or to owned land.
	Several high yields look like production not divided by area; only the 3 clearest were removed.
"

	notes <- "
	One record per household and crop (maize, paddy rice, upland rice); livestock numbers are in the long table.
	Eight households without maize or rice are not included.
	Yields are farmer estimates for the main season of 2023, converted from Mg/ha.
	The 'prod_' columns are copies of the 'yield_' columns; they were used for 17 yields that were 0 in 'yield_'.
	Yield of 0 on land with the crop is set to NA.
	Yields of 25000 (maize, K237), 13333 (maize, K269) and 25000 kg/ha (paddy, K268) are set to NA.
	Yields of 140 and 200 kg/ha (upland rice, K27 and N199) are set to NA.
	Income is in thousand LAK per year; checked with the income from maize, which is in LAK.
	Paddy rice is irrigated if the household has irrigated land; no irrigation data for maize.
	Coordinates are district centroids; the villages were not located.
	NOT PROCESSED
	Counts and scores without details: nutrient sources, trees, water constraints, climate damage, reasons for change.
	Income from maize, cattle and forest products; share of food bought; fodder shortage; mechanization indices; TLU in 2020.
	foof_copping: labelled both as weeks and as months.
"

	uri <- "doi:10.71682/10549336"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT;LFN",
		publication = "hdl:10883/35403",
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none", 
		carob_contributor = "Blessing Dzuda",
		carob_LLM = "Claude Opus 5.6",
		carob_date = "2026-06-26",
		carob_completion = 75,	
		carob_effort = 6
	)
	
	f <- ff[basename(ff) == "Laos 2024 farm characterization for typologies MFS.xlsx"]
	r <- carobiner::read.excel(f, sheet="data", na=c("", "NA", "na"))

	age_groups <- c("0"="18-24", "0.3"="25-34", "0.6"="35-44", "0.9"="45-54", "1.2"="55-64", "1.5"=">65")
	edu <- c("0"="none", "0.5"="primary", "1"="secondary", "1.5"="high school", "2"="postgraduate")
	ethnic <- c("Hmong-Iwmien"="Hmong-Mien", "Lao-Tai"="Lao-Tai", "Mone-Khmer"="Mon-Khmer")

	d1 <- data.frame(
		hhid = r$f_id,
		country = "Laos",
		adm1 = "Xiangkhoang",
		# GADM spelling. "Moke" is Morkmay (Mok) district
		adm2 = c(Kham="Kham", Moke="Morkmay", Nonghet="Nonghed")[r$district],
		location = r$village,
		ethnicity = unname(ethnic[r$ethnics]),
		age_group = unname(age_groups[as.character(r$f_age_i)]),
		education = unname(edu[as.character(r$school_i)]),
		hh_size = r$hh_members,
		# includes girls: in 26 households the shares of women and children add up to more than 100%
		hh_female = round(r$hh_memwom_s * r$hh_members / 100),
		hh_child_15 = round(r$hh_memchild_s * r$hh_members / 100),
		farmland = r$surface_ha,
		farmland_owned = r$ownland_ha,
		land_irrigated = r$irri_ha,
		# shares of the land used for main crops and vegetables, and for fodder
		cropland = r$surface_ha * (r$ha23_crops + r$ha23_vegs) / 100,
		grassland = r$surface_ha * r$ha23_fodders / 100,
		TLU = r$tlu_2023,
		# thousand LAK per year. For example, K3 has 29,000 and gets 93.1% from crops; that is 
		# equal to its income from maize (27,000,000 LAK)
		hh_income = as.numeric(r$inco_mon) * 1000,
		farm_income_perc = r$inc_cropping + r$inc_livestock,
		off_farm_income = as.numeric(r$inco_mon) * 1000 * r$inck_offfarm / 100,
		currency = "LAK",
		farm_labour = as.numeric(r$crop_lab),
		n_equipment = r$mch_n,
		house_distance_min = r$plot_dist,
		market_timeto = r$mark_dist,
		market_transport = "motorbike"
	)

	# the yield columns have some zeros where the "prod_" column has the yield (for M61, 6 t/ha 
	# on 0.5 ha agrees with an income of 12 million LAK at the usual maize price of about 4000 LAK/kg)
	d2a <- data.frame(
		hhid = r$f_id,
		crop = "maize",
		crop_area = r$surface_ha * r$ha23_maize_s / 100,
		yield = 1000 * ifelse(r$yield_maizem == 0, as.numeric(r$prod_maize), as.numeric(r$yield_maizem)),
		percentage_sold = as.numeric(r$prods_maize)
	)
	d2b <- data.frame(
		hhid = r$f_id,
		crop = "rice",
		landscape_position = "lowland",
		flooded = TRUE,
		irrigated = r$irri_ha > 0,
		crop_area = r$surface_ha * r$ha23_paddy_s / 100,
		yield = 1000 * ifelse(r$yield_paddym == 0, as.numeric(r$prod_paddy), as.numeric(r$yield_paddym))
	)
	d2c <- data.frame(
		hhid = r$f_id,
		crop = "rice",
		landscape_position = "upland",
		flooded = FALSE,
		irrigated = FALSE,
		crop_area = r$surface_ha * r$ha23_rice_s / 100,
		yield = 1000 * as.numeric(r$yield_uplandm)
	)
	d2 <- carobiner::bindr(d2a, d2b, d2c)
	d2$yield[which(d2$yield == 0)] <- NA
	# drop crops that the household does not grow
	d2 <- d2[d2$crop_area > 0 | !is.na(d2$yield), ]
	# a few records have a yield but no area
	d2$crop_area[d2$crop_area == 0] <- NA
	d2$percentage_sold[is.na(d2$yield)] <- NA
	d2$yield_part <- "grain"
	d2$yield_isfresh <- TRUE

	# implausibly high or low yields
	i <- (d2$crop == "maize" & d2$yield > 12000) | (d2$crop == "rice" & (d2$yield > 10000 | d2$yield < 300))
	d2$yield[which(i)] <- NA

	d <- merge(d1, d2, by="hhid")

	geo <- data.frame(
		adm2 = c("Kham", "Morkmay", "Nonghed"),
		longitude = c(103.6574, 103.9981, 103.9249),
		latitude = c(19.7589, 19.0724, 19.5603),
		geo_uncertainty = c(35266, 37324, 47903),
		geo_source = "GADM 4.1, adm2",
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="adm2", all.x=TRUE)

	d$trial_id <- d$hhid
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	# the survey was done from December 2023 to May 2024, about the year 2023
	d$survey_year <- 2024L
	d$planting_date <- "2023"

	dlong <- data.frame(
		hhid = rep(r$f_id, 3),
		animal = rep(c("cattle", "pig", "poultry"), each=nrow(r)),
		heads = c(r$livcow23_n, as.numeric(r$livpig23_n), as.numeric(r$livpouktry23_n))
	)
	dlong <- dlong[!is.na(dlong$heads) & (dlong$hhid %in% d$hhid), ]

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
