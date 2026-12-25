# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# variety_adoption_year: first year in which the farmer grew the variety
# information_source: main source of information about the variety
# variety_decision_maker: sex of the person who decided to use the variety (male, female or both)
# disadoption_reason: reason for no longer growing the variety, or its main weakness
# adopted_crop_management: crop management practices adopted by the household
# adopted_nutrient_management: nutrient management practices adopted by the household
# adopted_pest_management: pest management practices adopted by the household
# adopted_postharvest_technology: postharvest technologies adopted by the household

carob_script <- function(path) {

"
Area Based Farm Household Survey in the Philippines for the Metrics and Indicators for Tracking in RICE project

An Area-Based Farm Household Survey is a structured field methodology used within international agricultural initiatives like the Metrics and Indicators for Tracking in RICE project. Spearheaded by the International Rice Research Institute (IRRI), this dual approach integrates ground-level microeconomic data with macro spatial tracking to measure the sustainability, productivity, and socio-economic transformation of smallholder rice systems. 

In the CGIAR Research Program on Rice (formerly known as the Global Rice Science Partnership, or GRiSP), monitoring and evaluation (M&E) relies on an integrated framework of metrics to track progress. This structure was refined under the MISTIG project (Metrics and Indicators for Tracking in GRiSP) to map directly to CGIAR’s Intermediate Development Outcomes (IDOs). 

The primary M&E tracking metrics and indicators are categorized below by their targeted developmental impact areas: 
1. Productivity and Yield Indicators 
2. Economic and Livelihood Indicators 
3. Resource-Use Efficiency and Environmental Sustainability 
4. Technology Adoption and Scale Metrics 
5. Institutional Capacity and Science Quality Indicators 

The area of focus is in 4 rice major producing provinces of the Philippines (see below) with a total sampling size of 200 conducted during the crop calendar of 2016 (2 season data capture). 1. Bulacan 2. Nueva Ecija 3. Pampanga 4.Tarlac 

Trained Partner Enumerators to perform Data Collection: Central Luzon State University
"

	issues <- "
	The data do not show in which of the four provinces (Bulacan, Nueva Ecija, Pampanga, Tarlac) a household is.
	There is no yield, and it is not known in which years and seasons a variety was grown after its first year.
	The varieties 342 and 344 are assumed to be NSIC Rc342 and NSIC Rc344.
"

	notes <- "
	Survey in 2016 of 198 households. One record per household and variety that it has used.
	Most households have the same area for all their varieties; these were grown one after the other.
	Seven records without a variety were removed.
	NSIC Rc132H is SL-8H; that name is used, as in the other surveys.
	An adoption year of 2104 is 2014.
	Practices (pesticides, manure, tractors, pumps, combine) are for the household in 2016, and not for a variety.
	The surveys in Indonesia (doi:10.7910/DVN/F6R3HR), Vietnam (JG34OJ) and Myanmar (MAO1ZJ) have the same variables.
	Practices that were not adopted are FALSE or 'none'; those with a reason for having stopped are not in use.
	Traction, implements, harvest and irrigation are NA if not adopted, as the method used instead is not known.
	Coordinates are the center of the four provinces.
	No household used zero or minimum tillage, or said that it still grew a variety (still_growing in the other surveys).
	NOT PROCESSED
	Area, first year, source of information and gender for each practice; 'other' practices.
"

	uri <- "doi:10.7910/DVN/D4LRZP"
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
		carob_LLM = "Codex GPT-6;Claude Opus 5.6",
		carob_completion = 85
	)

	r1 <- haven::read_sav(ff[basename(ff) == "Improved_rice_varieties.sav"])
	r1 <- as.data.frame(haven::as_factor(r1))

	x <- as.character(r1$adoption_ph_rice_var)
	i <- is.na(x) | (x == "Others (specify)")
	x[i] <- r1$adoption_other_variety[i]
	traits <- as.character(r1$adoption_Improved_rice_varieties)

	d <- data.frame(
		hhid = as.character(r1$HHID),
		name = tolower(gsub(" ", "", x)),
		field_size = as.numeric(r1$adoption_C_PlotSize),
		variety_traits = tolower(ifelse(traits %in% c("Hybrid", "Others (specify)"), NA, traits)),
		variety_type = ifelse(traits %in% "Hybrid", "hybrid", NA),
		information_source = tolower(r1$adoption_source_technology),
		variety_decision_maker = tolower(r1$adoption_family_technology),
		variety_adoption_year = as.integer(r1$year_adoption),
		disadoption_reason = tolower(r1$reason_disadoption)
	)
	d <- d[d$name != "", ]
	d$field_size[d$field_size == 0] <- NA
	d$variety_adoption_year[d$variety_adoption_year == 2104] <- 2014L
	d$disadoption_reason[d$disadoption_reason == "others (specify)"] <- NA

	## standardized variety names
	# e.g. "nsic2011rc238", "nsicrc218sr", "308"
	pattern <- "^(psb|nsic)?(20[0-9]{2})?(rc)?([0-9]{2,3})(h?)(sr)?$"
	rc <- grepl(pattern, d$name)
	number <- as.integer(sub(pattern, "\\4", d$name[rc]))
	d$variety <- d$name
	d$variety[rc] <- paste0(ifelse(number <= 102, "PSB Rc", "NSIC Rc"), number, toupper(sub(pattern, "\\5", d$name[rc])))
	varieties <- c("nsicrc132h"="SL-8H", "sl8"="SL-8H", "sl7"="SL-7H", "sl9"="SL-9H", "biganteplus"="Bigante Plus", "il29"="IL 29",
		"il300"="IL 300", "il700"="IL 700", "gsr11"="GSR 11", "ir64"="IR64", "diamondx"="Diamond X", "superdiamond"="Super Diamond",
		"offspring"="Offspring", "optimus"="Optimus", "phb77"="PHB77", "phb71"="PHB71", "pg18"="PG18", "abante"="Abante",
		"elgrande"="Elgrande", "destiny"="Destiny", "quadroalas"="Quadro Alas")
	i <- d$name %in% names(varieties)
	d$variety[i] <- unname(varieties[d$name[i]])
	d$variety_alt <- ifelse(d$variety == "SL-8H", "NSIC Rc132H", NA)
	d$variety_type[grepl("Rc[0-9]+H$|^SL-|^PHB|^Bigante", d$variety)] <- "hybrid"
	d$variety_type[grepl("Rc[0-9]+$|^IR64$|^GSR", d$variety)] <- "inbred"
	d$name <- NULL

	## practices of the household. Each table has one row for each household and practice
	files <- c("adopt_crop_mgt.sav", "adopt_farm_mach.sav", "adopt_nutrient_mgt.sav", "adopt_pest_mgt.sav", "adopt_post_tech.sav", "adopt_water_mgt.sav")
	practice <- lapply(files, \(f) {
		x <- haven::as_factor(haven::read_sav(ff[basename(ff) == f]))
		stopped <- x[[grep("disadopt$", names(x))]]
		# practices with a reason for having stopped are not in use
		data.frame(hhid = as.character(x$HHID), technology = as.character(x[[3]]), adopted = ifelse(stopped == "", as.character(x[[4]]), "No"))
	})
	practice <- do.call(rbind, practice)

	terms <- as.data.frame(matrix(byrow=TRUE, ncol=3, c(
		"Practice crop rotation", "adopted_crop_management", "crop rotation",
		"Raised beds", "adopted_crop_management", "raised beds",
		"Build soil and water conservation structures", "adopted_crop_management", "soil and water conservation structures",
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
	for (v in c("land_prep_traction", "planting_implement", "harvest_method", "irrigation_lifting", "irrigation_scheduling")) {
		practice[[v]][practice[[v]] %in% "none"] <- NA
	}
	practice$planting_method <- c("drum seeder"="direct seeding", "transplanter"="transplanting", "drum seeder;transplanter"="direct seeding;transplanting")[practice$planting_implement]
	practice$irrigated <- ifelse(is.na(practice$irrigation_lifting) & is.na(practice$irrigation_scheduling), NA, TRUE)

	d <- merge(d, practice, by="hhid", all.x=TRUE)
	# the pumps are for shallow tube wells
	d$irrigation_source <- ifelse(is.na(d$irrigation_lifting), NA, "groundwater")

	d$survey_year <- 2016L
	d$country <- "Philippines"
	d$location <- "Central Luzon"
	d$longitude <- 120.794
	d$latitude <- 15.360
	d$geo_uncertainty <- 99000
	d$geo_from_source <- FALSE
	d$geo_source <- "https://github.com/faeldon/philippines-json-maps"

	d$crop <- "rice"
	d$trial_id <- d$hhid
	d$record_id <- as.integer(1:nrow(d))
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
