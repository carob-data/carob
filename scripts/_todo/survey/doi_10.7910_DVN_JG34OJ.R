# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# variety_adoption_year: first year in which the farmer grew the variety
# information_source: main source of information about the variety
# variety_decision_maker: sex of the person who decided to use the variety (male, female or both)
# still_growing: TRUE if the remarks say that the farmer was still growing the variety, otherwise NA
# disadoption_reason: reason for no longer growing the variety, or its main weakness
# adopted_crop_management: crop management practices adopted by the household
# adopted_nutrient_management: nutrient management practices adopted by the household
# adopted_pest_management: pest management practices adopted by the household
# adopted_postharvest_technology: postharvest technologies adopted by the household

carob_script <- function(path) {

"Area Based Farm Household Survey in Vietnam for the Metrics and Indicators for Tracking in RICE project

An Area-Based Farm Household Survey is a structured field methodology used within international agricultural initiatives like the Metrics and Indicators for Tracking in RICE project. Spearheaded by the International Rice Research Institute (IRRI), this dual approach integrates ground-level microeconomic data with macro spatial tracking to measure the sustainability, productivity, and socio-economic transformation of smallholder rice systems.

In the CGIAR Research Program on Rice (formerly known as the Global Rice Science Partnership, or GRiSP), monitoring and evaluation (M&E) relies on an integrated framework of metrics to track progress. This structure was refined under the MISTIG project (Metrics and Indicators for Tracking in GRiSP) to map directly to CGIAR’s Intermediate Development Outcomes (IDOs).

The primary M&E tracking metrics and indicators are categorized below by their targeted developmental impact areas:
1. Productivity and Yield Indicators
2. Economic and Livelihood Indicators
3. Resource-Use Efficiency and Environmental Sustainability
4. Technology Adoption and Scale Metrics
5. Institutional Capacity and Science Quality Indicators

The area of focus is in 5 regions (Part of Mekong Delta region) of Southern Vietnam (see below) with a total sampling size of 205 conducted during the crop calendar of 2016 (2 season data capture).
1.An Giang
2. Long An
3. Dong Thap
4. Soc Trang
5. Can Tho

Trained Partner Enumerators to perform Data Collection: Institute of Policy and Strategy for Agriculture and Rural Development - IPSARD"

issues <- "
	Villages, districts and provinces are not in the data. All households have the same coordinates (Can Tho), and geo_uncertainty covers the 5 provinces.
	Raised beds (202 of 205 households) and urea super granules (120) are much more common than expected. The questions may have been understood in another way.
	The season and year in which a variety was grown are not known, so planting_date is missing.
	It is mostly not known if a variety was still grown at the time of the survey (still_growing is TRUE for 1 record).
"

notes <- "
	Household survey about the adoption of rice varieties and practices, for the seasons of 2015-2016. One record for each household and variety.
	The records are all varieties that a household adopted in the past 3 years, currently planted or not. The areas can therefore not be added up.
	There are no yields.
	The manual of the survey is in the dataset for Myanmar (doi:10.7910/DVN/MAO1ZJ). The surveys in Indonesia, Vietnam and Myanmar have the same variables.
	Areas are in ha in the data. The area of household 954 was 0 because the unit is missing; it is 1 ha.
	The interviews were from November 2016 to February 2017.
	variety is the name from the list, or else the name that was typed by the enumerator. The two differ for 3 records.
	Practices, machines and pesticides are for the household; most were used on the whole rice area. They are the same for all its varieties.
	Practices that were not adopted are FALSE or 'none'. Traction, tillage, implements, harvest and irrigation are NA in that case, as the method used instead is not known.
	Pumps were asked as pumps for shallow tube wells, but irrigation_source was left out as many are probably used for surface water.
	OM_used only refers to compost and green manure.
	Two-digit adoption years are the number of years before 2016 and were converted.
	NOT PROCESSED: area, year, source of information and training by practice; 'other' practices; drip or sprinkler irrigation, laser levelling (fewer than 5 households).
	NOT PROCESSED: sex of the person trained about a variety, and remarks of the enumerators.
"

	uri <- "doi:10.7910/DVN/JG34OJ"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI",
		publication = NA,
		project = "MISTIR",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Codex GPT-6; Claude Opus 5.6",
		carob_completion = 90
	)

	r <- haven::as_factor(haven::read_sav(ff[basename(ff) == "Improved_rice_varieties.sav"]))

	variety <- as.character(r$adoption_vn_rice_var)
	# the name was typed if it was not in the list
	i <- is.na(variety) | variety %in% c("Others (specify)", "Var. Lokal")
	variety[i] <- r$adoption_other_variety[i]

	d <- data.frame(
		hhid = as.character(r$HHID),
		country = "Vietnam",
		crop = "rice",
		variety = trimws(variety),
		variety_traits = tolower(r$adoption_Improved_rice_varieties),
		field_size = r$adoption_C_PlotSize,
		variety_adoption_year = as.integer(ifelse(r$year_adoption < 100, 2016 - r$year_adoption, r$year_adoption)),
		information_source = as.character(r$adoption_source_technology),
		variety_decision_maker = tolower(r$adoption_family_technology),
		still_growing = ifelse(grepl("still|stil |stll|stiil|in use", tolower(r$adoption_improve_var_notes)), TRUE, NA),
		disadoption_reason = tolower(r$reason_disadoption)
	)
	d$variety_traits[d$variety_traits %in% "others (specify)"] <- NA
	d$information_source[d$information_source %in% "Others (specify)"] <- "other"
	d$disadoption_reason[d$disadoption_reason %in% "others (specify)"] <- NA

	# spelling of names, as in the list and as retyped
	spelling <- c("jasmine"="Jasmine", "nang hoa 9"="Nang Hoa 9", "nep"="Nep", "nep 3 thang"="Nep 3 Thang", "ag 103"="AG103", "bc 10"="BC10", "c 10"="C10", "pc 10"="PC10",
		"st 20"="ST20", "vd 20"="VD20", "ir 4625"="IR4625", "ir 50404"="IR50404", "ir50404"="IR50404", "dt10"="DT10", "nep ck92"="Nep CK92",
		"thien ung 8"="Thien Uu 8", "thien uu"="Thien Uu 8", "thien uu 8"="Thien Uu 8")
	i <- tolower(d$variety) %in% names(spelling)
	d$variety[i] <- spelling[tolower(d$variety[i])]
	d$variety <- sub("^OM ", "OM", d$variety)

	# the unit is missing for household 954, which has 1 ha for all practices
	i <- is.na(r$adoption_unit)
	d$field_size[i] <- r$adoption_area_technology[i]

	## practices of the household. Each table has one row for each household and practice
	files <- c("adopt_crop_mgt.sav", "adopt_farm_mach.sav", "adopt_nutrient_mgt.sav", "adopt_pest_mgt.sav", "adopt_post_tech.sav", "adopt_water_mgt.sav")
	practice <- lapply(files, \(f) {
		x <- haven::as_factor(haven::read_sav(ff[basename(ff) == f]))
		data.frame(hhid = as.character(x$HHID), technology = as.character(x[[3]]), adopted = as.character(x[[4]]))
	})
	practice <- do.call(rbind, practice)

	terms <- as.data.frame(matrix(byrow=TRUE, ncol=3, c(
		"Practice crop rotation", "adopted_crop_management", "crop rotation",
		"Raised beds", "adopted_crop_management", "raised beds",
		"Build soil and water conservation structures", "adopted_crop_management", "soil and water conservation structures",
		"Practice zero or minimum tillage", "land_prep_method", "minimum tillage",
		"Retain crop residues on fields", "residue_prevcrop_used", "yes",
		"2-wheel tractor", "land_prep_traction", "2 wheel tractor",
		"4-wheel tractor", "land_prep_traction", "4 wheel tractor",
		"Drum seeder", "planting_implement", "drum seeder",
		"Mechanical transplanter", "planting_implement", "transplanter",
		"Combined harvester and Thresher", "harvest_method", "combine harvester",
		"Diesel pump for STW", "irrigation_lifting", "diesel pump",
		"Electric pump for STW", "irrigation_lifting", "electric pump",
		"Use Alternate Wetting & Drying (AWD)", "irrigation_scheduling", "alternate wetting and drying",
		"Recommended fertilizer doses", "adopted_nutrient_management", "recommended fertilizer rates",
		"Urea Super Granule (USG)", "adopted_nutrient_management", "urea super granule",
		"Leaf Color Chart (LCC)", "adopted_nutrient_management", "leaf color chart",
		"Crop/Nutrient Manager", "adopted_nutrient_management", "crop manager",
		"Weather advisories", "adopted_nutrient_management", "weather advisories",
		"Use of compost or green manure", "OM_used", "yes",
		"Use Integrated Pest Management (IPM)", "adopted_pest_management", "integrated pest management",
		"1 must do, 5 reductions", "adopted_pest_management", "1 must do 5 reductions",
		"3R3G", "adopted_pest_management", "3 reductions 3 gains",
		"Hormones/pheromones", "adopted_pest_management", "hormones or pheromones",
		"Use of pesticides", "pesticide_used", "yes",
		"Herbicides", "herbicide_used", "yes",
		"Power thresher", "adopted_postharvest_technology", "power thresher",
		"Plastic/poly-bags for seed storage", "adopted_postharvest_technology", "seed storage in plastic bags",
		"Metal/plastic drum for seed storage", "adopted_postharvest_technology", "seed storage in drums",
		"Rice straw use", "adopted_postharvest_technology", "straw use"
	)))
	names(terms) <- c("technology", "variable", "term")
	practice <- merge(practice, terms, by="technology")
	practice$term[practice$adopted %in% "No"] <- "none"
	practice$term[is.na(practice$adopted)] <- NA
	practice <- aggregate(practice["term"], practice[c("hhid", "variable")], \(x) {
		used <- sort(x[x != "none"])
		if (length(used) > 0) paste(used, collapse=";") else if (anyNA(x)) NA else "none"
	})
	practice <- reshape(practice, idvar="hhid", timevar="variable", direction="wide")
	names(practice) <- sub("^term\\.", "", names(practice))
	for (v in c("residue_prevcrop_used", "OM_used", "pesticide_used", "herbicide_used")) {
		practice[[v]] <- practice[[v]] == "yes"
	}
	# it is not known what was used instead
	for (v in c("land_prep_method", "land_prep_traction", "planting_implement", "harvest_method", "irrigation_lifting", "irrigation_scheduling")) {
		practice[[v]][practice[[v]] %in% "none"] <- NA
	}
	practice$planting_method <- c("drum seeder"="direct seeding", "transplanter"="transplanting", "drum seeder;transplanter"="direct seeding;transplanting")[practice$planting_implement]
	practice$irrigated <- ifelse(is.na(practice$irrigation_lifting) & is.na(practice$irrigation_scheduling), NA, TRUE)

	# unique() removes varieties that were entered twice
	d <- merge(unique(d), practice, by="hhid", all.x=TRUE)
	d$survey_year <- 2016L

	d$latitude <- 10.045
	d$longitude <- 105.747
	d$geo_uncertainty <- 140000
	d$geo_source <- "LLM memory"
	d$geo_from_source <- FALSE

	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
