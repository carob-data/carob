# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# irrigation_method: bottle (a plastic bottle with small holes next to the plant)

## NEW VARIABLES
# mulched (logical): was mulch applied?
# trenches (logical): are there trenches to conserve water in the field?
# grass_bunds (logical): are there grass bunds in the field?
# pruned (logical): were the trees or shrubs pruned or desuckered?
# pest_traps (logical): were pest traps used?

carob_script <- function(path) {

"
Enhancing Resilient and Adaptive Agricultural Livelihoods In Uganda—Scaling of Successful Technologies - Annual Outcome Survey Dataset

The Activity aims to improve smallholder farmers’ livelihoods through increased incomes resulting from increased yields, better organization, and coordination of farmers, improved post-harvest handling, and improved business models. The scaling will encompass the targeting of a broader geographical coverage, a more significant number of beneficiaries adopting and utilizing the successful technologies, tools, approaches, and lessons, and in engaging with more private and public stakeholders, thereby enhancing the resilience of agricultural livelihoods. The activity covers 18 districts in six regions of Uganda, which were selected based on the USAID GFSS ZOI. These include districts in Central Uganda (Luweero and Nakaseke); Northern Uganda (Gulu, Oyam, Lira, and Apac); Eastern Uganda (Mbale, Manafwa, Sironko, and Iganga); Karamoja (Abim); Southwestern Uganda (Rakai, Isingiro, Ntungamo, and Bushenyi); and Western Uganda (Kabarole, Kamwenge, and Bundibugyo).
"

	issues <- "
	One interview date is in November 2023, a year after the others.
	About 60 of the 531 GPS points are not in the reported district.
	The questionnaire does not say if coffee is cherries, parchment or clean beans; it is taken to be clean beans.
	Beans are assumed to be common bean; the species is not stated.
	Variety and pesticide names are as given by the farmers; some can not be identified.
"

	notes <- "
	doi:10.25502/2fxj-4240/d has the same 531 households, without the farmer groups. It was rejected.
	One record for each household, crop (coffee, bean, maize) and season with a crop area or harvest.
	The coffee area was asked once and is used for both seasons. For coffee, harvest_date is the year of the season.
	Areas are in acres (1 acre is 0.4046863 ha) and harvests in kg. field_size is the total area of the crop.
	Zero harvests are NA. Yields below 10 or above 10,000 kg/ha are NA, also if the area is below 0.005 ha.
	cooperative_member is TRUE if the name of a farmer group or cooperative was given.
	Shocks were asked for the household for the past 12 months, not by crop.
	hh_income is the farm and off-farm income of two seasons; amounts between 0 and 1,000 UGX are NA.
	Shade trees per ha of coffee are in tree_density.
	'Mechanical' weeding includes hoes and slashers in the questionnaire.
	NOT PROCESSED: area by practice, who takes decisions, gap filling, stumping, water harvesting, shade tree species.
	NOT PROCESSED: other soil and cultural practices (text), post-harvest handling, food security.
	NOT PROCESSED: names and phone numbers of respondents.
"

	uri <- "doi:10.25502/jwb9-3t24/d"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA; NARO",
		publication = NA,
		related_to = "survey:doi_10.25502_1bst-0536_d",
		project = "ERAAL",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon;Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "eraal-annual-outcome-survey_2022.csv"]
	f2 <- ff[basename(ff) == "data_dictionary_eraal-annual-outcome-survey.csv"]
	r <- read.csv(f1, check.names = FALSE, na.strings = c("", "NA", "N/A"), fileEncoding = "CP1252")
	## the column names are not unique; use the (unique) names in the dictionary, which has the same order
	r2 <- read.csv(f2, check.names = FALSE, fileEncoding = "CP1252")
	names(r) <- trimws(r2$description_abstract[nzchar(r2$Column)])

	yesno <- c(Yes=TRUE, No=FALSE)

	## income (UGX) from two seasons. Amounts below 1000 UGX are not possible
	income <- data.frame(r$What_was_your_on_farm_income_from_seasons_July_December_2021, r$What_was_your_on_farm_income_from_seasons_January_to_May_2022, r$What_was_your_off_farm_income_from_seasons_July_December_2021, r$What_was_your_off_farm_income_from_seasons_January_to_May_2022)
	income[income > 0 & income < 1000] <- NA

	group_name <- tolower(trimws(r$PO_name_group_cooperative_name))

	hh <- data.frame(
		hhid = as.character(r$ID),
		interview_date = substr(r$Date_of_interview, 1, 10),
		survey_year = 2022L,
		country = "Uganda",
		adm1 = carobiner::fix_name(trimws(r$District), "title"),
		adm3 = carobiner::fix_name(trimws(r$Subcounty), "title"),
		adm4 = carobiner::fix_name(trimws(r$Parish), "title"),
		location = carobiner::fix_name(trimws(r$Village), "title"),
		latitude = as.numeric(r$GPS_Location_latitude),
		longitude = as.numeric(r$GPS_Location_longitude),
		elevation = as.numeric(r$GPS_Location_altitude),
		geo_uncertainty = as.numeric(r$GPS_Location_precision),
		geo_from_source = TRUE,
		geo_source = "GPS",
		sex = tolower(trimws(r$Beneficiary_sex)),
		age = as.numeric(r$Beneficiary_age),
		civil_status = tolower(trimws(r$Beneficiary_Marital_status)),
		education_years = as.numeric(r$Beneficiary_level_of_Education),
		is_head = unname(yesno[r$Are_you_the_head_of_the_household]),
		cooperative_member = !(group_name %in% c("none", "non", "no", "nil", "na", "no cooperative")),
		farmland_owned = as.numeric(r$Total_land_owned) * 0.4046863,
		farmland_rentedin = as.numeric(r$Total_land_leased_in) * 0.4046863,
		farmland_rentedout = as.numeric(r$Total_land_leased_out) * 0.4046863,
		cropland_used = as.numeric(r$Total_land_cultivated) * 0.4046863,
		hh_income = rowSums(income),
		currency = "UGX",
		stress = paste0(
			ifelse(r$Did_you_experience_any_of_these_16_shocks_during_the_past_12_months_Too_much_rain %in% 1, "excess water;", ""),
			ifelse(r$Did_you_experience_any_of_these_16_shocks_during_the_past_12_months_Too_little_rain %in% 1, "drought;", ""),
			ifelse(r$Did_you_experience_any_of_these_16_shocks_during_the_past_12_months_Disease_affecting_crops %in% 1, "disease;", ""),
			ifelse(r$Did_you_experience_any_of_these_16_shocks_during_the_past_12_months_Pests_affecting_crops %in% 1, "pests;", ""),
			ifelse(r$Did_you_experience_any_of_these_16_shocks_during_the_past_12_months_Theft_of_crops %in% 1, "theft;", ""))
	)
	hh$cooperative_member[is.na(group_name)] <- NA
	hh$stress <- gsub(";$", "", hh$stress)
	hh$stress[hh$stress == ""] <- NA
	hh$adm1[hh$adm1 == "Luweero"] <- "Luwero"
	hh$adm3[hh$adm3 == "Lwamaggwa"] <- "Lwamagwa"
	hh$adm3[hh$adm3 == "Kyeizoba"] <- "Kyeizooba"
	hh$adm4[hh$adm4 == "Nasuuti"] <- "Nasuti"
	hh$adm4[hh$adm4 == "Kindunduma"] <- "Kidunduma"
	hh$education_years[hh$education_years > 25] <- NA
	## altitude of 0 m is missing
	hh$elevation[hh$elevation == 0] <- NA

	d1 <- data.frame(
		hhid=as.character(r$ID), crop="coffee", season="second",
		planting_date=NA, harvest_date="2021",
		field_size=as.numeric(r$Area_cultivated_with_coffee),
		harvest=as.numeric(r$What_was_your_coffee_yield_from_the_season_of_July_to_December_2021),
		variety_type=r$Do_you_have_any_improved_coffee_varieties_on_your_farm,
		variety=r$Which_improved_coffee_varieties_do_you_grow_on_your_farm,
		biocide_used=unname(yesno[r$Did_you_apply_pesticides_fungicides_in_coffee]),
		biocide_product=r$Specify_other_pesticides_fungicidesapplied_in_coffee,
		weeded=unname(yesno[r$Did_you_apply_mechanical_weeding_in_coffee]),
		herbicide_used=unname(yesno[r$Did_you_apply_chemical_weed_control_herbicide_application_in_coffee]),
		OM_used=unname(yesno[r$Did_you_apply_manure_in_coffee]),
		fertilizer_used=unname(yesno[r$Did_you_apply_inorganic_fertilizers_in_coffee]),
		line_sowing=NA,
		cover_crop_used=unname(yesno[r$Did_you_plant_cover_crops_in_coffee]),
		intercropped=unname(yesno[r$Did_you_plant_intercrops_with_coffee]),
		bottle=unname(yesno[r$Did_you_apply_bottle_irrigation_in_coffee]),
		drip=unname(yesno[r$Did_you_apply_drip_irrigation_in_coffee]),
		sprinkler=unname(yesno[r$Did_you_apply_sprinkler_irrigation_in_coffee]),
		mulched=unname(yesno[r$Did_you_apply_mulching_in_coffee]),
		trenches=unname(yesno[r$Did_you_have_trenches_in_coffee]),
		grass_bunds=unname(yesno[r$Did_you_have_grass_bunds_in_coffee]),
		pruned=unname(yesno[r$Did_you_prune_and_or_desucker_your_coffee]),
		pest_traps=unname(yesno[r$Do_you_have_pest_traps_in_your_coffee_garden]),
		shade_trees=as.numeric(r$What_number_of_shade_trees_do_you_have_in_your_coffee_garden)
	)
	d2 <- data.frame(
		hhid=as.character(r$ID), crop="coffee", season="first",
		planting_date=NA, harvest_date="2022",
		field_size=as.numeric(r$Area_cultivated_with_coffee),
		harvest=as.numeric(r$What_was_your_coffee_yield_from_the_season_of_Janaury_to_May_2022),
		variety_type=r$Do_you_have_any_improved_coffee_varieties_on_your_farm,
		variety=r$Which_improved_coffee_varieties_do_you_grow_on_your_farm,
		biocide_used=unname(yesno[r$Did_you_apply_pesticides_fungicides_in_coffee]),
		biocide_product=r$Specify_other_pesticides_fungicidesapplied_in_coffee,
		weeded=unname(yesno[r$Did_you_apply_mechanical_weeding_in_coffee]),
		herbicide_used=unname(yesno[r$Did_you_apply_chemical_weed_control_herbicide_application_in_coffee]),
		OM_used=unname(yesno[r$Did_you_apply_manure_in_coffee]),
		fertilizer_used=unname(yesno[r$Did_you_apply_inorganic_fertilizers_in_coffee]),
		line_sowing=NA,
		cover_crop_used=unname(yesno[r$Did_you_plant_cover_crops_in_coffee]),
		intercropped=unname(yesno[r$Did_you_plant_intercrops_with_coffee]),
		bottle=unname(yesno[r$Did_you_apply_bottle_irrigation_in_coffee]),
		drip=unname(yesno[r$Did_you_apply_drip_irrigation_in_coffee]),
		sprinkler=unname(yesno[r$Did_you_apply_sprinkler_irrigation_in_coffee]),
		mulched=unname(yesno[r$Did_you_apply_mulching_in_coffee]),
		trenches=unname(yesno[r$Did_you_have_trenches_in_coffee]),
		grass_bunds=unname(yesno[r$Did_you_have_grass_bunds_in_coffee]),
		pruned=unname(yesno[r$Did_you_prune_and_or_desucker_your_coffee]),
		pest_traps=unname(yesno[r$Do_you_have_pest_traps_in_your_coffee_garden]),
		shade_trees=as.numeric(r$What_number_of_shade_trees_do_you_have_in_your_coffee_garden)
	)
	d3 <- data.frame(
		hhid=as.character(r$ID), crop="common bean", season="second",
		planting_date="2021", harvest_date=NA,
		field_size=as.numeric(r$What_area_of_land_that_was_cultivated_with_beans_from_the_season_of_July_to_December_2021),
		harvest=as.numeric(r$What_was_your_bean_yield_from_the_season_of_July_to_December_2021),
		variety_type=r$Did_you_plant_improved_bean_varieties_on_your_farm_in_the_season_of_July_to_December_2021,
		variety=r$Which_improved_bean_varieties_did_you_grow_on_your_farm_in_the_season_of_July_to_December_2021,
		biocide_used=unname(yesno[r$Did_you_apply_pesticides_fungicides_in_beans_in_the_season_of_July_to_Decemebr_2021]),
		biocide_product=r$Which_pesticides_fungicides_did_you_apply_in_beans_in_the_season_ofJuly_to_Decemebr_2021,
		weeded=unname(yesno[r$Did_you_apply_mechanical_weeding_in_beans_of_in_the_season_of_July_to_December_2021]),
		herbicide_used=unname(yesno[r$Did_you_apply_herbicides_in_beans_in_the_season_of_July_to_December_2021]),
		OM_used=unname(yesno[r$Did_you_apply_manure_in_beans_in_the_season_of_July_to_Decemeber_2021]),
		fertilizer_used=unname(yesno[r$Did_you_apply_inorganic_fertilizers_in_beans_in_the_season_of_July_to_December_2021]),
		line_sowing=unname(yesno[r$Did_you_practice_line_planting_to_maintain_the_recommended_beans_densities_in_the_season_of_July_to_December_2021]),
		cover_crop_used=NA,
		intercropped=NA,
		bottle=NA,
		drip=NA,
		sprinkler=NA,
		mulched=NA,
		trenches=unname(yesno[r$Did_you_have_trenches_in_beans_in_the_season_of_July_to_Decemeber_2021]),
		grass_bunds=NA,
		pruned=NA,
		pest_traps=NA,
		shade_trees=NA
	)
	d4 <- data.frame(
		hhid=as.character(r$ID), crop="common bean", season="first",
		planting_date="2022", harvest_date=NA,
		field_size=as.numeric(r$What_area_of_land_that_was_cultivated_with_beans_from_the_season_of_January_to_May_2022),
		harvest=as.numeric(r$What_was_your_bean_yield_from_the_season_of_January_to_May_2022),
		variety_type=r$Did_you_plant_improved_bean_varieties_on_your_farm_in_the_season_of_January_to_May_2022,
		variety=r$Which_improved_bean_varieties_did_you_grow_on_your_farm_in_the_season_of_January_to_May_2022,
		biocide_used=unname(yesno[r$Did_you_apply_pesticides_fungicides_in_beans_in_the_season_of_January_to_May_2022]),
		biocide_product=r$Which_pesticides_fungicides_did_you_apply_in_beans_in_the_season_of_January_to_May_2022,
		weeded=unname(yesno[r$Did_you_apply_mechanical_weeding_in_beans_in_the_season_of_January_to_May_of_2022]),
		herbicide_used=unname(yesno[r$Did_you_apply_herbicides_in_beans_in_the_season_of_January_to_May_2022]),
		OM_used=unname(yesno[r$Did_you_apply_manure_in_beans_in_the_season_of_January_to_May_2022]),
		fertilizer_used=unname(yesno[r$Did_you_apply_inorganic_fertilizers_in_beans_in_the_season_of_January_to_May_2022]),
		line_sowing=unname(yesno[r$Did_you_practice_line_planting_to_maintain_the_recommended_beans_densities_in_the_season_of_January_to_July_2022]),
		cover_crop_used=NA,
		intercropped=NA,
		bottle=NA,
		drip=NA,
		sprinkler=NA,
		mulched=NA,
		trenches=unname(yesno[r$Did_you_have_trenches_in_beans_in_the_season_of_January_to_May_22022]),
		grass_bunds=NA,
		pruned=NA,
		pest_traps=NA,
		shade_trees=NA
	)
	d5 <- data.frame(
		hhid=as.character(r$ID), crop="maize", season="second",
		planting_date="2021", harvest_date=NA,
		field_size=as.numeric(r$What_area_of_land_that_was_cultivated_with_maize_from_the_season_of_July_to_December_2021),
		harvest=as.numeric(r$What_was_your_maize_yield_from_the_season_of_July_to_December_2021),
		variety_type=r$Did_did_you_plant_improved_maize_varieties_on_your_farm_from_the_season_of_July_to_December_2021,
		variety=r$Which_improved_maize_varieties_Did_you_grow_on_your_farm_from_the_season_of_July_to_December_2021,
		biocide_used=(unname(yesno[r$Did_you_apply_pesticides_fungicides_in_maize_from_the_season_of_July_to_December_2021])) | (unname(yesno[r$Did_you_apply_other_pesticides_fungicides_used_in_maize_from_the_season_of_July_to_December_2021])),
		biocide_product=r$Specify_other_pesticides_fungicides_used_in_maize_from_the_season_of_July_to_December_2021,
		weeded=unname(yesno[r$Did_you_apply_mechanical_weeding_in_maize_from_the_season_of_July_to_December_2021]),
		herbicide_used=unname(yesno[r$Did_you_apply_herbicides_in_maize_from_the_season_of_July_to_December_2021]),
		OM_used=unname(yesno[r$Did_you_apply_manure_in_maize_from_the_season_of_July_to_December_2021]),
		fertilizer_used=unname(yesno[r$Did_you_apply_inorganic_fertilizers_in_maize_from_the_season_of_July_to_December_2021]),
		line_sowing=unname(yesno[r$Did_you_practice_line_planting_to_maintain_the_recommended_densities_in_maize_from_the_season_of_July_to_December_2021]),
		cover_crop_used=unname(yesno[r$Did_you_plant_cover_crops_in_maize_from_the_season_of_July_to_December_2021]),
		intercropped=NA,
		bottle=NA,
		drip=unname(yesno[r$Did_you_apply_drip_irrigation_in_maize_from_the_season_of_July_to_December_2021]),
		sprinkler=unname(yesno[r$Did_you_apply_sprinkler_irrigation_in_maize_from_the_season_of_July_to_December_2021]),
		mulched=NA,
		trenches=unname(yesno[r$Did_you_have_trenches_in_maize_from_the_season_of_July_to_December_2021]),
		grass_bunds=NA,
		pruned=NA,
		pest_traps=NA,
		shade_trees=NA
	)
	d6 <- data.frame(
		hhid=as.character(r$ID), crop="maize", season="first",
		planting_date="2022", harvest_date=NA,
		field_size=as.numeric(r$What_area_of_land_that_was_cultivated_with_maize_from_the_season_of_January_to_May_2022),
		harvest=as.numeric(r$What_was_your_maize_yield_from_the_season_of_January_to_May_2022),
		variety_type=r$Did_did_you_plant_improved_maize_varieties_on_your_farm_from_the_season_of_January_to_May2022,
		variety=r$Which_improved_maize_varieties_Did_you_grow_on_your_farm_from_the_season_of_January_to_May2022,
		biocide_used=(unname(yesno[r$Did_you_apply_pesticides_fungicides_in_maize_from_the_season_of_January_to_May_2022])) | (unname(yesno[r$Did_you_apply_other_pesticides_fungicides_used_in_maize_from_the_season_of_January_to_May_2022])),
		biocide_product=r$Specify_other_pesticides_fungicides_used_in_maize_from_the_season_of_January_to_May_2022,
		weeded=unname(yesno[r$Did_you_apply_mechanical_weeding_in_maize_from_the_season_of_January_to_May_2022]),
		herbicide_used=unname(yesno[r$Did_you_apply_herbicides_in_maize_from_the_season_of_January_to_May_2022]),
		OM_used=unname(yesno[r$Did_you_apply_manure_in_maize_from_the_season_of_January_to_May_2022]),
		fertilizer_used=unname(yesno[r$Did_you_apply_inorganic_fertilizers_in_maize_from_the_season_of_January_to_May_2022]),
		line_sowing=unname(yesno[r$Did_you_practice_line_planting_to_maintain_the_recommended_densities_in_maize_from_the_season_of_January_to_May_2022]),
		cover_crop_used=unname(yesno[r$Did_you_plant_cover_crops_in_maize_from_the_season_of_January_to_May_2022]),
		intercropped=NA,
		bottle=NA,
		drip=unname(yesno[r$Did_you_apply_drip_irrigation_in_maize_from_the_season_of_January_to_May_2022]),
		sprinkler=unname(yesno[r$Did_you_apply_sprinkler_irrigation_in_maize_from_the_season_of_January_to_May_2022]),
		mulched=NA,
		trenches=unname(yesno[r$Did_you_have_trenches_in_maize_from_the_season_of_January_to_May_2022]),
		grass_bunds=NA,
		pruned=NA,
		pest_traps=NA,
		shade_trees=NA
	)

	d <- rbind(d1, d2, d3, d4, d5, d6)

	## standard names for the varieties
	d$variety <- gsub("[\\[\\]()]", " ", tolower(d$variety), perl=TRUE)
	d$variety <- gsub("([0-9]) +long", "\\1;long", d$variety)
	d$variety <- paste0(";", gsub(" *([,;/&]| and ) *", ";", trimws(d$variety)), ";")
	variety_names <- c(
		"[^;]*(clonal|colonal|colono)[^;]*"="clonal", "([^;]*coron[^;]*|coral cut)"="Corona",
		"[^;]*(elite|alite|e-light)[^;]*"="elite", "[^;]*(robusta|robasta|robester|rubaster)[^;]*"="Robusta",
		"[^;]*arabica[^;]*"="Arabica", "(nyasaland|nasaland|nasland)"="Nyasaland", "sl ?([0-9]+)[.]?"="SL\\1",
		"kr *1 to 7"="KR1-KR7", "kr *([0-9])"="KR\\1", "(kr?|rk)( lines?| variety| distributed| doesn)?[^;0-9]*"="KR",
		"naro ?b?(eans?)? ?([0-9]+)"="NAROBEAN \\2", "naro ?b(ean)?"="NAROBEAN",
		"(nabe|nab|babe|nabin|naby|navin|n) ?([0-9]+)"="NABE \\2",
		"(and )?(nambaa?[lr]e|mbale) (omumpi|short|small)"="Nambale short", "(nambaa?[lr]e|mbale) (omuwanvu|long)"="Nambale long",
		"(naro bean |and )?nambaa?le( kanyebwa| [0-9])?"="Nambale", "kan[a-z]*wa"="Kanyebwa", "(black|green|yellow|white|red|big)( small)?( spotted)?( beans?| variety)"="\\1", "k ?(20|132)"="K\\1",
		"(naro- )?long(e|er)? *(five|5) *-? *d"="Longe 5D", "long(e|er)? *(five|5) *h?"="Longe 5", "((long(e|er)? *)?(ten|10) *-? *h[a-z]*)"="Longe 10H",
		"long(e|er)? *(ten|10)"="Longe 10", "long(e|er)? *([0-9]+) *h?"="Longe \\2", "long(e|er)? *6 *d"="Longe 6D",
		"m?ba[zsj][aou]+ka"="Bazooka", "n?dk *777"="DK777", "(dk *)?80?31"="DK8031", "dk *([0-9]+)"="DK\\1", "dk"="DK",
		"champion[^;]*"="Champion", "ki[po]e*ke"="Kipeke", "kawanda[^;]*"="Kawanda", "dt ?mark"="DT Mark", "tembo"="Tembo",
		## not a variety name
		"([0-9.]+|d|0|npk|big size|short|long|doesn[^;]*|not sure|[^;]*(cutting|seedling|cutti|cutim|farmers)[^;]*)"="")
	for (i in seq_along(variety_names)) {
		d$variety <- gsub(paste0("(?<=;)", names(variety_names)[i], "(?=;)"), variety_names[i], d$variety, perl=TRUE)
	}
	d$variety <- gsub("^;+|;+$", "", gsub(";+", ";", d$variety))
	d$variety[d$variety %in% c("", "NA")] <- NA

	## standard names for the pesticides
	d$biocide_product <- paste0(";", gsub(" *([,;/&]| and |[a-z]\\K *[.](?=[a-z])) *", ";", tolower(trimws(d$biocide_product)), perl=TRUE), ";")
	product_names <- c(
		"cyper[. ]rocket"="Cyper;Rocket", "rocket[ .]+tafuga"="Rocket;Tafgor", "rocket cyper"="Rocket;Cyper", "roc?ket[^;]*"="Rocket", "stri(ck|k)er[^;]*"="Striker",
		"(du+d+[uey]?|doodo|did|dude) ?(c|s|sc)yp?[^;]*"="Dudu Cyper", "cyper dudu"="Dudu Cyper",
		"(du+d+[uey]?|doodo) (a|e)[^;]*"="Dudu Acelamectin", "(dudu|dude) ?f[ea]n[^;]*"="Dudu Fenos",
		"(du+d+u|doodo) (match|march|much)"="Dudu Match", "(du+d+u)"="Dudu", "(s|c)yph?er"="Cyper",
		"(taf|tof|tuff|turf|tarf)[^;]*"="Tafgor", "nor?dox[^;]*"="Nordox", "copper oxychloride"="copper oxychloride",
		"(copper|cooper)[^;]*"="copper", "mancozebe?"="mancozeb", "victor[^;]*"="Victory", "karet[ae]"="Karate", "lala ?force"="Lala Force",
		"[^;]*(doesn|don't|does not|not sure|cotton pesticide|government|spectr?um)[^;]*"="unknown",
		## not a pesticide
		"([0-9.]+|[an]|na|can|none|urea|npk[^;]*|super *grow|n?omo|boa?o?ster|weed master)"="",
		"[^;]*( ash|ashes|herbs|organic|maize plus)[^;]*"="",
		"[^;]*(prun|pluck|sucker|stuckering|burning|planting|cutting|digging|trench|slashing|uproot|shade|bees|hand pick)[^;]*"="")
	for (i in seq_along(product_names)) {
		d$biocide_product <- gsub(paste0("(?<=;)", names(product_names)[i], "(?=;)"), product_names[i], d$biocide_product, perl=TRUE)
	}
	d$biocide_product <- gsub("^;+|;+$", "", gsub(";+", ";", d$biocide_product))
	d$biocide_product[d$biocide_product %in% c("", "NA")] <- NA
	d$biocide_used[!is.na(d$biocide_product)] <- TRUE

	## areas are in acres and harvests in kg
	d$field_size <- d$field_size * 0.4046863
	d$field_size[d$field_size == 0] <- NA
	d$harvest[d$harvest == 0] <- NA
	d <- d[!(is.na(d$field_size) & is.na(d$harvest)), ]
	d$yield <- d$harvest / d$field_size
	d$yield[d$yield < 10 | d$yield > 10000 | d$field_size < 0.005] <- NA
	d$harvest <- NULL
	d$tree_density <- d$shade_trees / d$field_size
	d$tree_density[d$field_size < 0.005 | d$tree_density > 2000] <- NA
	d$shade_trees <- NULL

	d$variety_type <- c("improved", "local")[match(d$variety_type, c("Yes", "No"))]
	d$OM_type <- c("farmyard manure", "none")[match(d$OM_used, c(TRUE, FALSE))]
	d$planting_method <- ifelse(d$line_sowing %in% TRUE, "line sowing", NA)
	d$line_sowing <- NULL

	## weeding with a hoe, slasher or machine is called "mechanical" in the questionnaire
	d$weeding_done <- d$weeded | d$herbicide_used
	d$weeding_method <- ifelse(d$weeded %in% TRUE, "manual or mechanical", NA)
	d$weeding_method[d$herbicide_used %in% TRUE] <- "chemical"
	d$weeding_method[(d$weeded %in% TRUE) & (d$herbicide_used %in% TRUE)] <- "manual or mechanical;chemical"
	d$weeding_method[d$weeding_done %in% FALSE] <- "none"
	d$weeded <- NULL

	d$irrigated <- d$bottle | d$drip | d$sprinkler
	d$irrigated[d$crop == "maize"] <- (d$drip | d$sprinkler)[d$crop == "maize"]
	d$irrigation_method <- paste0(ifelse(d$bottle %in% TRUE, "bottle;", ""), ifelse(d$drip %in% TRUE, "drip;", ""), ifelse(d$sprinkler %in% TRUE, "sprinkler;", ""))
	d$irrigation_method <- gsub(";$", "", d$irrigation_method)
	d$irrigation_method[d$irrigation_method == ""] <- NA
	d$irrigation_method[d$irrigated %in% FALSE] <- "none"
	d$bottle <- d$drip <- d$sprinkler <- NULL

	d$yield_part <- ifelse(d$crop == "maize", "grain", "seed")
	d$yield_isfresh <- TRUE
	d$yield_moisture <- as.numeric(NA)
	d$crop_cut <- FALSE

	d <- merge(hh, d, by="hhid")
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
