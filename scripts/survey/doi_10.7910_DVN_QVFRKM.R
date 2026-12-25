# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# planting_timing: sowing time relative to the recommended period (early, optimal, late)

## NEW VALUES
# season_constraint: constraints that influenced the time of sowing, according to the farmer; includes "group membership" and "land ownership"

carob_script <- function(path) {

"
Farmer field survey data on rice sowing dates, yield, and nutrient use in the Senegal River Valley

This dataset contains plot-level survey data collected from rice farmers’ fields to evaluate the influence of sowing date on rice yield and nutrient use efficiency under real smallholder production conditions. Data were collected through structured farmer surveys. The dataset captures variability in sowing dates, crop management practices, fertilizer use, and yield across contrasting seasons and production environments. The data reflect farmer decision making rather than controlled experimental treatments, making it particularly suitable for assessing agronomic performance under realistic management conditions. Linking sowing date information with yield and nutrient input data, the dataset enables analysis of optimal planting windows, yield penalties associated with delayed sowing, and implications for nutrient use efficiency in rice-based systems. The dataset supports agronomic research, digital advisory tool development, and evidence-based extension recommendations. (2025-12-15)
"

issues <- "
	The GPS coordinates in the source do not match the villages. Records of the same village are up to 120 km apart, and records from the lower, middle and upper delta cover the same longitudes. They look shuffled, and were not used. The data provider may have the correct order.
	The source of the village coordinates is not known, except for Ross-Bethio (GeoNames), Diawar and Thiago (LLM memory).
	One dry season field was sown on 2024-07-23 and one wet season field on 2024-03-25. The season may be wrong. Kept as reported.
	field_size is the total rice field size managed by the farmer; 6 of these are larger than 40 ha and may be the fields of a group.
"

notes <- "
	hhid is the row number, as there is no farmer identifier. The same farmer may be included for both seasons.
	A trial_id is a village and sowing date.
	All fields are irrigated: the source has 'Irrigated rice system, Dry and wet season' in the metadata.
	The maturity date in the source is the sowing date plus the growth duration of the variety. It is not an observation.
	The three parts of the delta (bas, moyen, haut) are in region, as lower, middle and upper delta.
	Occupations were translated from French.
	K_fertilizer is not reported.
	Diawar had the coordinates of Diawara, near Bakel, 400 km away. Ross-Bethio was 27 km from its position in GeoNames. Thiago had been merged with Thiagar, which is another village.
	NOT PROCESSED
	gps_lat, gps_long: see issues.
	nue_kg_kg, pue_kg_kg: computed from yield and N or P.
	sowing_date_julian_day: does not match the sowing date for 350 of the 364 records.
"

	uri <- "doi:10.7910/DVN/QVFRKM"
	group <- "survey"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "AfricaRice",
		publication = NA,
		project = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "yield",
		carob_completion = 100,
		carob_contributor = "Blessing Dzuda",
		carob_date = "2025-06-15",
		design = NA,
		carob_LLM = "Claude Opus 5.6"
	)

	f <- ff[basename(ff) == "data.xls"]
	r <- carobiner::read.excel(f)

	occupations <- c("Agriculteur"="farmer", "Agricultrice"="farmer", "Agriculture"="farmer", "Producteur"="farmer", "Étudiant"="student", "Transporteur"="transporter", "Commerçant"="trader", "Commerçante"="trader", "Transformatrice"="food processor", "Chauffeur"="driver", "Prestataire de services"="service provider", "Prestataire de services et producteur"="service provider;farmer", "Animateur"="facilitator", "ASP"="ASP", "Photographe"="photographer", "Enseignant"="teacher", "Instituteur arabe"="Arabic teacher", "Opérateur économique"="business operator", "Menuisier"="carpenter", "Ouvrier"="labourer", "Tapissier"="upholsterer", "Mécanicien"="mechanic", "Maçon"="mason", "Irrigateur GDS"="irrigator", "Electricien"="electrician", "Fonctionnaire"="civil servant", "Employé à la SOCAS"="employee of SOCAS")

	d <- data.frame(
		hhid = as.character(1:nrow(r)),
		country = "Senegal",
		region = c("Bas delta"="lower delta", "Moyen delta"="middle delta", "Haut delta"="upper delta")[r$landscape],
		location = trimws(r$village),
		survey_year = as.integer(r$year),
		sex = c("Masculin"="male", "Feminin"="female")[r$farmer_gender],
		age = as.numeric(r$farmer_age),
		occupation = occupations[trimws(r$farmer_occupation)],
		field_size = r$field_size_ha,
		crop = "rice",
		variety = r$main_variety_use,
		maturity_days = as.numeric(r$variety_duration),
		season = c("DS"="dry", "WS"="wet")[r$season],
		planting_method = r$sowing_mode,
		planting_date = as.character(as.Date(r$sowing_date)),
		planting_timing = c("early"="early", "optimum"="optimal", "late"="late")[r$sowing_window],
		transplanting_days = ifelse(r$sowing_mode == "transplanting", r$time_btw_sowing_transplanting, NA),
		N_fertilizer = r$n_applied_kg_ha,
		P_fertilizer = r$p_applied_kg_ha,
		fertilizer_used = r$n_applied_kg_ha > 0 | r$p_applied_kg_ha > 0,
		irrigated = TRUE,
		yield = as.numeric(r$yield_t_ha) * 1000,
		yield_part = "grain",
		yield_moisture = as.numeric(NA),
		yield_isfresh = TRUE,
		on_farm = TRUE,
		is_survey = TRUE,
		geo_from_source = FALSE
	)

	# one column for each constraint, with "yes" or "no" (and once "nyes")
	constraints <- c(salinity="salinity", draught="drought", flooding="flood", cold="cold", heat="heat", weed="weeds", pest="pests", diseases="diseases", membership="group membership", land_ownership="land ownership", unavailability_seeds="seed", unavailabitity_fertiliser="fertilizer", unavaibility_labor="labour", irrigation="irrigation", unavailability_credit="credit", delay_acquiring_financing="financing")
	rr <- r[, paste0("factor_affecting_sowing_", names(constraints))]
	d$season_constraint <- apply(rr, 1, \(i) paste(constraints[grepl("yes", i)], collapse=";"))
	d$season_constraint[d$season_constraint == ""] <- "none"

	d$location[d$location == "Débi"] <- "Debi"
	d$location[d$location == "Kassack nord"] <- "Kassack Nord"
	d$location[d$location == "Keur mbaye"] <- "Keur Mbaye"
	d$location[d$location == "Ross-Bèthio"] <- "Ross-Bethio"

	d$trial_id <- paste(d$location, d$planting_date, sep="_")

	loc <- data.frame(
		location = c("Mbagame", "Debi", "Mbilor", "Mboltogne", "Kassack Nord", "Ndiareme", "Ndieurba", "Diawar", "Ronkh", "Maka Diama", "Ndiatene", "Fanaye", "Rosso", "Kheune", "Ndelle", "Savoigne", "Keur Mbaye", "Lougue Demisse", "Ross-Bethio", "Bokhol", "Gaé", "Thiagar", "Thiago", "Thillene", "Wassoul", "Lampsar", "Ndombo", "Dagana", "Ndiol", "Mboundoum"),
		latitude = c(16.49, 16.467, 16.508, 16.474, 16.266, 16.558, 16.546, 16.45, 16.475, 16.2, 16.5, 16.534, 16.42, 16.5, 16.267, 16.2, 16.495, 16.484, 16.273, 16.532, 16.578, 16.5, 16.41, 16.26, 16.478, 16.4, 16.433, 16.483, 16.399, 16.4),
		longitude = c(-16.145, -16.283, -15.584, -15.854, -16.283, -15.443, -15.318, -16.05, -15.988, -16.4, -15.9, -15.211, -15.799, -16.1, -15.883, -16.3, -15.599, -16.084, -16.138, -15.395, -15.45, -15.9, -15.72, -16.307, -16.025, -16.1, -15.7, -15.6, -15.964, -16.1),
		geo_source = "source not recorded"
	)
	loc$geo_source[loc$location == "Ross-Bethio"] <- "GeoNames"
	i <- loc$location %in% c("Diawar", "Thiago")
	loc$geo_source[i] <- "LLM memory"
	loc$geo_uncertainty <- ifelse(i, 15000, NA)

	d <- merge(d, loc, by="location", all.x=TRUE)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
