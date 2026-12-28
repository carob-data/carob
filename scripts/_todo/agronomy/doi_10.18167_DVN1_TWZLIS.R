# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# ear_yield: weight of the dried maize ears, without husks (kg/ha)
# lodged_density: density of lodged or broken maize plants (plants/ha)
# striga_density: density of maize plants attacked by Striga (plants/ha)
# soil_fertility_class: fertility of the field according to the study ("degraded", "fertile")
# years_since_clearing: number of years since the field was cleared
# replanted: was there replanting (gap filling)?


carob_script <- function(path) {

"
Essai intensification du maïs au Nord Cameroun (2013)

Essais mis en place chez des producteurs dans deux grappes de villages du Nord Cameroun en 2013 dans l'objectif d'étudier la faisabilité de l'intensification de la culture du maïs. Des résultats d'analyses de sols sur chaque essai sont parvenus après ces valorisations qui peuvent donner lieu à d'autres interprétations
"

issues <- "
	The formulation of the zinc sulfate is not reported; it was assumed to be anhydrous (40.5% Zn, 19.9% S).
	The amount of manure in six farmer practice plots at Ngong (NP) is not reported.
	The herbicide, and the variety and spacing of the farmer practice plots (NP), are not reported.
	The moisture content of the dried grain is not reported.
	The soil analyses are restricted on Dataverse.
"

notes <- "
	NI1 and NI2 are two levels of intensification, NP is the practice of the farmer; two blocks per field.
	NP plots of fields NgD16 (nothing emerged) and NgF17 (no plants at harvest) failed; yield is zero.
	Fertilizer composition, CMS 2019 variety, spacing and manure (4 t/ha in NI2) are from the protocols and the publication.
	Field NgF20 is NgD20 (degraded in all plots), and village Ngalaba is Ngabala.
	At Gashiga, six NP rows without urea dose have a total dose equal to the NPK dose; urea is zero.
	At Gashiga, the number of ears is for the harvested 64 m2; at Ngong it is per ha, and the biomass is in t/ha.
	The weed scores are from 1 to 10 (method of the CEB).
	Weather: days with less than 23 hourly observations at Garoua were removed.
	NOT PROCESSED: hilling dates, rainfall at Gashiga (only for periods of ten days).
"

	uri <- "doi:10.18167/DVN1/TWZLIS"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIRAD",
		publication = "doi:10.1051/cagri/2016048",
		project = NA,
		design = "RCBD",
		data_type = "on-farm experiment",
		treatment_vars = "N_fertilizer;P_fertilizer;K_fertilizer;S_fertilizer;Zn_fertilizer;OM_used;seed_treatment;herbicide_used",
		response_vars = "yield;dmy_residue;plant_height;cob_density",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "operations culturales ensemble parcelles.xlsx"]
	r1 <- carobiner::read.excel(f, sheet = "donini_Ngong", na = c("", "NA", "Néant"))
	r2 <- carobiner::read.excel(f, sheet = "donini_gashiga", na = c("", "NA", "Néant"))

	d1 <- data.frame(
		location = "Ngong",
		field = r1[["code parcelle"]],
		site = r1$village,
		rep = as.integer(r1$BLOCS),
		treatment = r1[["Modalités"]],
		ploughed = r1[["labour ?"]] == "oui",
		hilled = r1[["Buttage ?"]] == "oui",
		planting_date = as.character(as.Date(r1[["Date semis"]])),
		harvest_date = as.character(as.Date(r1[["Date récolte"]])),
		herbicide_used = r1[["Herbicidage ?"]] == "oui",
		herbicide_dap = r1[["Délais herbicidage"]],
		npk_dap = r1[["Délais application NPK"]],
		urea_dap1 = r1[["Délais épandage urée"]],
		urea_dap2 = r1[["Délais urée 2"]],
		urea_dap3 = r1[["Délais urée 3"]],
		seed_treated = r1[["Traitement des semences ?"]] == "oui",
		replanted = r1[["Resemis ?"]] == "oui",
		weeding_times = as.integer(r1[["Nombre herbicidage sarclages et buttage"]]),
		weeding_dates = as.character(as.Date(r1[["Date premier désherbage (mécanique ou chimique)"]])),
		OM_used = r1[["Apports organiques"]] == "oui",
		OM_date = as.character(as.Date(r1[["Date apport organique"]])),
		npk = r1[["Dose NPK"]],
		urea = r1[["Dose urée"]],
		total = r1[["Dose totale engrais"]],
		fert_farmer = r1[["Jugement fertilité producteur"]],
		fert_study = r1[["Classe fertilité étude"]],
		years_since_clearing = r1[["Age défriche"]],
		weed1 = r1[["Cotation enherbement 15 JAL"]],
		weed2 = r1$COT2,
		lodged_density = r1$NPVER,
		height1 = r1$HAUT1,
		height2 = r1$HAUT2,
		density1 = r1$DENL,
		density2 = r1$DENR,
		striga_density = r1$NPSTR,
		cob_density = r1$NBEPI,
		# from t/ha
		dmy_residue = r1$BIOM * 1000,
		ear_yield = r1$RDEPI,
		yield = r1$RDGRA,
		shelling_percentage = r1$RDEGR,
		harvest_index = r1$PCGBI
	)

	# In this sheet, "Délais épandage urée" has dates, and "Délais  urée" has the days after planting
	d2 <- data.frame(
		location = "Gashiga",
		field = r2[["code parcelle"]],
		site = "Ngabala",
		rep = as.integer(r2$BLOCS),
		treatment = r2[["Modalités"]],
		ploughed = r2[["labour ?"]] == "oui",
		hilled = r2[["Buttage ?"]] == "oui",
		planting_date = as.character(as.Date(r2[["Date semis"]])),
		harvest_date = as.character(as.Date(r2[["Date récolte"]])),
		herbicide_used = r2[["Herbicidage ?"]] == "oui",
		herbicide_dap = r2[["Délais herbicidage"]],
		npk_dap = r2[["Délais application NPK"]],
		urea_dap1 = r2[["Délais  urée"]],
		urea_dap2 = r2[["Délais urée 2"]],
		urea_dap3 = r2[["Délais urée 3"]],
		seed_treated = r2[["Traitement des semences ?"]] == "oui",
		replanted = r2[["Resemis ?"]] == "oui",
		weeding_times = as.integer(r2[["Nombre herbicidage sarclages et buttage"]]),
		weeding_dates = as.character(as.Date(r2[["Date premier désherbage (mécanique ou chimique)"]])),
		OM_used = r2[["Apports organiques"]] == "oui",
		OM_date = as.character(as.Date(r2[["Date apport organique"]])),
		npk = r2[["Dose NPK"]],
		urea = r2[["Dose urée"]],
		total = r2[["Dose totale engrais"]],
		fert_farmer = r2[["Jugement fertilité producteur"]],
		fert_study = r2[["Classe fertilité étude"]],
		years_since_clearing = r2[["Age défriche"]],
		weed2 = r2$COT2,
		weed3 = r2$COT3,
		lodged_density = r2$NPVER,
		height1 = r2$HAUT1,
		height2 = r2$HAUT2,
		density1 = r2$DENL,
		density2 = r2$DENR,
		striga_density = r2$NPSTR,
		# from number per 64 m2
		cob_density = r2$NBEPI * 10000 / 64,
		dmy_residue = r2$BIOM,
		ear_yield = r2$RDEPI,
		yield = r2$RDGRA,
		shelling_percentage = r2$RDEGR,
		harvest_index = r2$PCGBI
	)

	d <- carobiner::bindr(d1, d2)
	d$field[d$field == "NgF20"] <- "NgD20"
	d$record_id <- 1:nrow(d)
	d$trial_id <- d$field
	d$block_id <- paste(d$field, d$rep, sep="_")
	d$plot_id <- paste(d$field, d$rep, d$treatment, sep="_")

	i <- is.na(d$urea) & (d$total == d$npk)
	d$urea[i] <- 0

	# from the protocol
	d$znso4 <- c("NP"=0, "NI1"=2, "NI2"=6)[d$treatment]
	d$fertilizer_used <- (d$npk + d$urea + d$znso4) > 0
	d$fertilizer_type <- paste0(ifelse(d$npk > 0, "NPK;", ""), ifelse(d$urea > 0, "urea;", ""), ifelse(d$znso4 > 0, "ZnSO4;", ""))
	d$fertilizer_type <- ifelse(d$fertilizer_used, gsub(";$", "", d$fertilizer_type), "none")
	d$fertilizer_amount <- d$npk + d$urea + d$znso4
	# NPKSB 22-10-15-5-2 (N-P2O5-K2O-S-B), and urea with 46% N
	d$N_fertilizer <- d$npk * 0.22 + d$urea * 0.46
	d$P_fertilizer <- d$npk * 0.10 / 2.29
	d$K_fertilizer <- d$npk * 0.15 / 1.2051
	d$S_fertilizer <- d$npk * 0.05 + d$znso4 * 0.199
	d$B_fertilizer <- d$npk * 0.02
	d$Zn_fertilizer <- d$znso4 * 0.405
	d$N_splits <- as.integer((d$npk > 0) + (d$urea > 0) + (!is.na(d$urea_dap2)) + (!is.na(d$urea_dap3)))
	d$fertilizer_dap <- paste(d$npk_dap, d$urea_dap1, d$urea_dap2, d$urea_dap3, sep=";")
	d$fertilizer_dap <- gsub("^NA;|;NA", "", d$fertilizer_dap)
	d$fertilizer_dap[d$fertilizer_dap == "NA"] <- NA

	d$OM_type <- ifelse(d$OM_used, "farmyard manure", "none")
	d$OM_amount <- ifelse(!d$OM_used, 0, ifelse(d$treatment == "NI2", 4000, NA))

	d$land_prep_method <- ifelse(d$ploughed & d$hilled, "ploughing;hilling",
		ifelse(d$ploughed, "ploughing", ifelse(d$hilled, "hilling", "none")))
	d$seed_treatment <- ifelse(!d$seed_treated, "none", ifelse(d$treatment == "NI2", "fipronil", "unknown"))
	d$herbicide_timing <- as.character(d$herbicide_dap)
	d$weeding_done <- d$weeding_times > 0

	i <- d$treatment %in% c("NI1", "NI2")
	d$variety[i] <- "CMS 2019"
	d$row_spacing[i] <- 80
	d$plant_spacing[i] <- 25
	d$plot_area <- 128

	d$crop <- "maize"
	d$yield_part <- "grain"
	d$yield_isfresh <- TRUE
	d$striga_infected <- d$striga_density > 0
	# not defined for plots without a harvest
	d$shelling_percentage[d$ear_yield == 0] <- NA
	d$harvest_index[d$ear_yield == 0] <- NA
	d$soil_type <- "ferruginous"
	d$soil_quality <- c("poor", "medium", "good")[d$fert_farmer]
	d$soil_fertility_class <- c("degraded", "fertile")[d$fert_study]

	d$country <- "Cameroon"
	d$adm1 <- "Nord"
	d$adm2 <- "Bénoué"
	i <- d$location == "Ngong"
	d$adm3 <- ifelse(i, "Tchéboa", "Demsa")
	d$longitude <- ifelse(i, 13.45, 13.35)
	d$latitude <- ifelse(i, 9.05, 9.5667)
	d$geo_from_source <- FALSE
	d$geo_source <- "doi:10.1051/cagri/2016048"
	d$geo_uncertainty <- 5000
	d$irrigated <- FALSE
	d$on_farm <- TRUE
	d$is_survey <- FALSE

	n <- nrow(d)
	height <- data.frame(
		record_id = rep(d$record_id, 2),
		DAP = rep(c(20L, 40L), each=n),
		plant_height = c(d$height1, d$height2)
	)
	# plots where nothing emerged
	height <- height[height$plant_height > 0, ]

	weeds <- data.frame(
		record_id = rep(d$record_id, 3),
		order = rep(1:3, each=n),
		timing = rep(c("15 days after emergence", "second assessment", "third assessment"), each=n),
		weed_severity = as.character(c(d$weed1, d$weed2, d$weed3)),
		severity_scale = "1-10"
	)
	weeds <- weeds[!is.na(weeds$weed_severity), ]

	density <- data.frame(
		record_id = rep(d$record_id, 2),
		growth_stage = rep(c("emergence", "harvest"), each=n),
		plant_density = c(d$density1, d$density2)
	)
	long <- carobiner::bindr(height, weeds, density)

	d[, c("field", "ploughed", "hilled", "herbicide_dap", "npk_dap", "urea_dap1", "urea_dap2", "urea_dap3", "seed_treated",
		"npk", "urea", "total", "znso4", "fert_farmer", "fert_study", "weed1", "weed2", "weed3", "height1", "height2", 
		"density1", "density2")] <- NULL

	# hourly data from the station of IRAD
	f3 <- ff[basename(ff) == "météo_station_synoptique_Garoua_2013.xlsx"]
	r3 <- carobiner::read.excel(f3, skip=5, col_names=FALSE)
	names(r3) <- c("time", "irad", "prec", "wspd", "wspdmx", "temp", "tmin", "tmax", "rhum", "dewp", "dewp_min")
	r3$date <- format(r3$time, "%Y-%m-%d")
	r3 <- r3[r3$date %in% names(which(table(r3$date) >= 23)), ]
	w1 <- aggregate(r3[, c("irad", "wspd", "temp", "rhum", "dewp")], r3["date"], mean)
	w1 <- merge(w1, aggregate(r3["prec"], r3["date"], sum), by="date")
	w1 <- merge(w1, aggregate(r3["tmin"], r3["date"], min), by="date")
	w1 <- merge(w1, aggregate(r3[, c("tmax", "wspdmx")], r3["date"], max), by="date")
	w1$station_name <- "IRAD Bocklé (Sanguéré), Garoua"
	w1$location <- "Garoua"
	w1$longitude <- 13.4136
	w1$latitude <- 9.3014

	# daily rainfall at Bibol (days in rows, months in columns); empty if there was no rain
	f4 <- ff[basename(ff) == "pluviometrie_cameroun_2013_gashiga_djalingo.xls"]
	r4 <- carobiner::read.excel(f4, sheet="Ngong 2013", skip=6, col_names=FALSE)
	r4 <- r4[r4[[1]] %in% 1:31, 1:13]
	w2 <- data.frame(
		date = paste("2013", rep(1:12, each=31), 1:31, sep="-"),
		prec = as.numeric(unlist(r4[, -1]))
	)
	w2$date <- as.character(as.Date(w2$date, "%Y-%m-%d"))
	w2 <- w2[!is.na(w2$date), ]
	w2$prec[is.na(w2$prec)] <- 0
	w2$station_name <- "Bibol"
	w2$location <- "Ngong"
	w2$longitude <- 13.4061
	w2$latitude <- 9.1541

	wth <- carobiner::bindr(w1, w2)
	wth$country <- "Cameroon"
	wth$adm1 <- "Nord"
	wth$adm2 <- "Bénoué"
	wth$geo_from_source <- FALSE
	wth$geo_source <- "LLM memory"
	wth$geo_uncertainty <- 5000

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
