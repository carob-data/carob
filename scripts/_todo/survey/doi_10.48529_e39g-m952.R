# R script for "carob"
# license: GPL (>=3)

# This DOI is Burkina Faso Enquête Multisectorielle Continue 2014.
# Mali EACI 2017 is a different study, already processed as doi:10.48529/0v50-h966.

## NEW VALUES
# crop: souchet, oseille, girofle, calebassier, autres, 50
# fertilizer_type: Burkina phosphate (grade not stated), NPK (grade not stated), DAP or other chemical fertilizer
# yield_part: bolls

## NEW VARIABLES
# none

carob_script <- function(path) {

"
Enquête Multisectorielle Continue 2014

The Burkina Faso Enquête Multisectorielle Continue 2014 is the result of strong demand from the Government of Burkina Faso to have a coherent system allowing the production of indicators for monitoring the SCADD and the MDGs . The system should be designed so that the indicators produced are comparable and harmonized as far as possible with what is done internationally.  It was administered in 4 rounds between January and December 2014.
There is a main questionnaire with attached specialized modules implemented in one or more of the rounds. The additional specialized modules were administered to a subsample of the entire sample when a smaller sample is adequate. Administering the core questionnaire for the survey should take 30 minutes. Each additional modules will also be limited to about 30 minutes. The employment and consumption modules were administered in each round.
"

issues <- "
	Farmer parcel area has no stated unit and is not used.
	Harvest kg per unit sometimes looks like a plot total.
	Crop code 50 has no crop name; other-crop free text is empty.
	NPK, Burkina phosphate, and DAP-or-other grades are not stated.
	Repeated plot-crop rows are kept.
	Unfinished harvests are kept as reported production.
	Very small GPS areas give extreme yields and fertilizer rates; kept as reported.
"

notes <- "
	Public files contain no latitude or longitude.
	Province centroids from GADM adm2 are used, with geo_from_source FALSE.
	geo_uncertainty is the GADM adm2 radius from each province centroid to its boundary.
	Province names are stored as GADM adm2; regions as GADM adm1.
	Plot area uses GPS hectares when the parcel was measured.
	Parcel-file GPS hectares are almost all 99 or 99.99 and are not used.
	Harvest uses kilogram quantity, otherwise quantity times the stated kg per unit.
	Kilogram harvests use the reported quantity.
	Crop area uses the stated percent of the parcel; pure stands without a percent use the parcel.
	Urea, phosphate, and NPK kilograms use kg and the stated 25, 50, and 100 kg sacks.
	Urea kilograms use grade 46-0-0.
	Root crops use yield_part roots.
	MISSING: survey coordinates, harvest moisture, harvest dates.
	NOT PROCESSED: farmer area, labour, sales, stocks, household modules.
	NOT PROCESSED: organic-fertilizer and biocide amounts in local units.
"

	uri <- "doi:10.48529/e39g-m952"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group, protocol = "LSMS")
	if (is.null(ff)) return(TRUE)

	meta <- carobiner::get_metadata(uri, path, group, major = 1, minor = 0,
		data_organization = "WB",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = NA,
		response_vars = "yield",
		carob_contributor = NA,
		carob_LLM = "Composer",
		carob_date = "202?-??-??",
		carob_completion = 45,
		carob_effort = 0,
		data_citation = "Institut National de la Statistique et de la Démographie. Enquête Multisectorielle Continue 2014. World Bank. https://doi.org/10.48529/e39g-m952"
	)

	fc <- ff[basename(ff) == "emc2014_agri_caracteristiques_cultures.csv"]
	fp <- ff[basename(ff) == "emc2014_agri_caracteristiques_parcelles.csv"]
	fg <- ff[basename(ff) == "emc2014_agri_gps.csv"]
	rc <- read.csv(fc, stringsAsFactors = FALSE, fileEncoding = "latin1", na.strings = c("", ".a", ".A"))
	rp <- read.csv(fp, stringsAsFactors = FALSE, fileEncoding = "latin1", na.strings = c("", ".a", ".A"))
	rg <- read.csv(fg, stringsAsFactors = FALSE, fileEncoding = "latin1", na.strings = c("", ".a", ".A"))

	crop_key <- data.frame(
		label = c("Mil", "Sorgho", "Riz Paddy", "Maïs", "Souchet", "Blé", "Fonio", "Niébé", "Voandzou", "Arachide", "Gombo", "Oseille", "Sésame", "Manioc", "Patate douce", "Pomme de terre", "Poivron", "Gingembre", "Girofle", "Menthe", "Epinard", "Céleri", "Persil", "Piment", "Melon", "Pastèque", "Laitue", "Chou", "Tomate", "Carotte", "Jaxatu", "Aubergine", "Oignon", "Concombre", "Courge", "Ail", "Haricot vert", "Calebassier", "Radis", "Navet", "Poireaux", "Amarante", "Coton", "Betterave", "Petits pois", "Taro", "Igname", "Autre (à préciser)", "50"),
		crop = c("pearl millet", "sorghum", "rice", "maize", "souchet", "wheat", "fonio", "cowpea", "bambara groundnut", "groundnut", "okra", "oseille", "sesame", "cassava", "sweetpotato", "potato", "bell pepper", "ginger", "girofle", "mint", "spinach", "celery", "parsley", "chili pepper", "melon", "watermelon", "lettuce", "cabbage", "tomato", "carrot", "jaxatu", "eggplant", "onion", "cucumber", "courge", "garlic", "green bean", "calebassier", "radish", "turnip", "leek", "amaranth", "cotton", "beetroot", "pea", "taro", "yam", "autres", "50"),
		yield_part = c("grain", "grain", "grain", "grain", NA, "grain", "grain", "seed", "seed", "seed", "fruit", NA, "seed", "roots", "roots", "tubers", "fruit", "rhizome", NA, "leaves", "leaves", "leaves", "leaves", "fruit", "fruit", "fruit", "leaves", "leaves", "fruit", "roots", "fruit", "fruit", "bulbs", "fruit", "fruit", "bulbs", "pod", "fruit", "roots", "roots", "leaves", "leaves", "bolls", "roots", "seed", "roots", "tubers", NA, NA),
		stringsAsFactors = FALSE
	)

	# GADM 4.1 adm2 centroids. geo_uncertainty is the adm_pointRadius distance from each centroid to the province boundary.
	geo <- data.frame(
		province = c("BALE", "BANWA", "KOSSI", "MOUHOUN", "NAYALA", "SOUROU", "COMOE", "LERABA", "KADIOGO", "BOULGOU", "KOULPELGO", "KOURITENGA", "BAM", "NAMENTENGA", "SANMATENGA", "BOULKIEMDE", "SANGUIE", "SISSILI", "ZIRO", "BAZEGA", "NAHOURI", "ZOUNDWEOGO", "GNAGNA", "GOURMA", "KOMANDJOARI", "KOMPIENGA", "TAPOA", "HOUET", "KENEDOUGOU", "TUY", "LOROUM", "PASSORE", "YATENGA", "ZONDOMA", "GANZOURGOU", "KOURWEOGO", "OUBRITENGA", "OUDALAN", "SENO", "SOUM", "YAGHA", "BOUGOURIBA", "IOBA", "NOUMBIEL", "PONI"),
		adm1 = c("Boucle du Mouhoun", "Boucle du Mouhoun", "Boucle du Mouhoun", "Boucle du Mouhoun", "Boucle du Mouhoun", "Boucle du Mouhoun", "Cascades", "Cascades", "Centre", "Centre-Est", "Centre-Est", "Centre-Est", "Centre-Nord", "Centre-Nord", "Centre-Nord", "Centre-Ouest", "Centre-Ouest", "Centre-Ouest", "Centre-Ouest", "Centre-Sud", "Centre-Sud", "Centre-Sud", "Est", "Est", "Est", "Est", "Est", "Haut-Bassins", "Haut-Bassins", "Haut-Bassins", "Nord", "Nord", "Nord", "Nord", "Plateau-Central", "Plateau-Central", "Plateau-Central", "Sahel", "Sahel", "Sahel", "Sahel", "Sud-Ouest", "Sud-Ouest", "Sud-Ouest", "Sud-Ouest"),
		adm2 = c("Balé", "Banwa", "Kossi", "Mouhoun", "Nayala", "Sourou", "Comoé", "Léraba", "Kadiogo", "Boulgou", "Koulpélogo", "Kouritenga", "Bam", "Namentenga", "Sanmatenga", "Boulkiemdé", "Sanguié", "Sissili", "Ziro", "Bazèga", "Nahouri", "Zoundwéogo", "Gnagna", "Gourma", "Komandjoari", "Kompienga", "Tapoa", "Houet", "Kénédougou", "Tuy", "Loroum", "Passoré", "Yatenga", "Zondoma", "Ganzourgou", "Kourwéogo", "Oubritenga", "Oudalan", "Séno", "Soum", "Yagha", "Bougouriba", "Ioba", "Noumbiel", "Poni"),
		longitude = c(-3.0734, -4.1711, -3.8808, -3.417, -3.0243, -3.016, -4.4301, -5.2668, -1.5023, -0.4495, 0.2019, -0.3157, -1.5862, -0.5087, -1.0304, -2.1458, -2.6138, -2.2303, -1.889, -1.4526, -1.2084, -0.9792, 0.0195, 0.629, 0.7306, 0.8861, 1.7404, -4.2554, -4.9787, -3.5188, -2.1704, -2.1692, -2.3848, -2.3758, -0.7738, -1.8127, -1.3072, -0.3323, -0.0322, -1.2885, 0.6015, -3.3821, -2.9691, -2.9557, -3.3576),
		latitude = c(11.7222, 12.254, 12.9242, 12.2008, 12.6965, 13.2495, 10.2982, 10.6174, 12.3225, 11.512, 11.4163, 12.1932, 13.4703, 13.1807, 13.2422, 12.3158, 12.2122, 11.3122, 11.6346, 11.9606, 11.2059, 11.5716, 12.944, 12.1432, 12.7484, 11.4335, 12.0701, 11.2917, 11.424, 11.4395, 13.9381, 12.9005, 13.6032, 13.1952, 12.2526, 12.6257, 12.6394, 14.653, 13.9479, 14.2368, 13.4042, 10.899, 11.0736, 9.8733, 10.3028),
		geo_uncertainty = c(69880, 71547, 64764, 69309, 45457, 68337, 98782, 51014, 49716, 69082, 51778, 51599, 53763, 92250, 86127, 49990, 70013, 93761, 63970, 65421, 62091, 50130, 77790, 96345, 64541, 69234, 97111, 97296, 74047, 75521, 57749, 69331, 86336, 41332, 50751, 44942, 54011, 79188, 65143, 88744, 74033, 48831, 40716, 56340, 76171),
		stringsAsFactors = FALSE
	)

	# Codebook lists 99 and 99.99 on the GPS hectare field.
	gps_ha <- rg$V22
	gps_ha[rg$V20 != "Oui" | is.na(gps_ha) | gps_ha <= 0 | gps_ha >= 99] <- NA
	dg <- data.frame(
		hhid = paste(rg$zd, rg$menage, sep = "_"),
		parcel = rg$V02,
		field_size = gps_ha,
		stringsAsFactors = FALSE
	)
	stopifnot(!anyDuplicated(dg[, c("hhid", "parcel")]))

	rc <- rc[!is.na(rc$Y04B), ]
	# Kilogram rows already use kg. Other units store kg per unit in Y09C.
	qty <- rc$Y09A
	per <- rc$Y09C
	prod <- rep(NA_real_, nrow(rc))
	is_kg <- !is.na(rc$Y09B) & rc$Y09B == "Kilogramme" & !is.na(qty)
	prod[is_kg] <- qty[is_kg]
	conv <- !is.na(rc$Y09B) & rc$Y09B != "Kilogramme" & !is.na(qty) & !is.na(per) & per > 0
	prod[conv] <- qty[conv] * per[conv]

	# Unused fertilizer rows store the label N'est pas utilisé in the quantity field.
	rp$V31AQUANTITE[rp$V31AQUANTITE == "N'est pas utilisé"] <- NA
	rp$V31BQUANTITE[rp$V31BQUANTITE == "N'est pas utilisé"] <- NA
	rp$V31CQUANTITE[rp$V31CQUANTITE == "N'est pas utilisé"] <- NA
	rp$V31DQUANTITE[rp$V31DQUANTITE == "N'est pas utilisé"] <- NA
	rp$V31AQUANTITE <- as.numeric(rp$V31AQUANTITE)
	rp$V31BQUANTITE <- as.numeric(rp$V31BQUANTITE)
	rp$V31CQUANTITE <- as.numeric(rp$V31CQUANTITE)
	rp$V31DQUANTITE <- as.numeric(rp$V31DQUANTITE)

	fert_kg <- function(amount, unit) {
		kg <- rep(NA_real_, length(amount))
		kg[!is.na(unit) & unit == "Kg"] <- amount[!is.na(unit) & unit == "Kg"]
		kg[!is.na(unit) & unit == "Petit sac (25 kg)"] <- amount[!is.na(unit) & unit == "Petit sac (25 kg)"] * 25
		kg[!is.na(unit) & unit == "Sac moyen (50 kg)"] <- amount[!is.na(unit) & unit == "Sac moyen (50 kg)"] * 50
		kg[!is.na(unit) & unit == "Gros sac (100 kg)"] <- amount[!is.na(unit) & unit == "Gros sac (100 kg)"] * 100
		kg
	}
	urea <- fert_kg(rp$V31AQUANTITE, rp$V31AUNITE)
	phos <- fert_kg(rp$V31BQUANTITE, rp$V31BUNITE)
	npk <- fert_kg(rp$V31CQUANTITE, rp$V31CUNITE)
	dap <- fert_kg(rp$V31DQUANTITE, rp$V31DUNITE)
	used_urea <- !is.na(rp$V31AUNITE) & rp$V31AUNITE != "N'est pas utilisé"
	used_phos <- !is.na(rp$V31BUNITE) & rp$V31BUNITE != "N'est pas utilisé"
	used_npk <- !is.na(rp$V31CUNITE) & rp$V31CUNITE != "N'est pas utilisé"
	used_dap <- !is.na(rp$V31DUNITE) & rp$V31DUNITE != "N'est pas utilisé"
	lab <- rep(NA_character_, nrow(rp))
	lab[used_urea] <- "urea"
	lab[used_phos] <- ifelse(is.na(lab[used_phos]), "Burkina phosphate", paste(lab[used_phos], "Burkina phosphate", sep = "; "))
	lab[used_npk] <- ifelse(is.na(lab[used_npk]), "NPK", paste(lab[used_npk], "NPK", sep = "; "))
	lab[used_dap] <- ifelse(is.na(lab[used_dap]), "DAP or other chemical fertilizer", paste(lab[used_dap], "DAP or other chemical fertilizer", sep = "; "))
	amt <- rowSums(cbind(urea, phos, npk, dap), na.rm = TRUE)
	amt[is.na(urea) & is.na(phos) & is.na(npk) & is.na(dap)] <- NA
	unknown <- (used_urea & is.na(urea)) | (used_phos & is.na(phos)) | (used_npk & is.na(npk)) | (used_dap & is.na(dap))
	amt[unknown] <- NA
	n_kg <- ifelse(!is.na(urea), urea * 0.46, 0)
	grade_unknown <- used_phos | used_npk | used_dap | unknown
	n_kg[grade_unknown] <- NA
	none <- !used_urea & !used_phos & !used_npk & !used_dap & !is.na(rp$V29) & rp$V29 == "Non"
	amt[none] <- 0
	n_kg[none] <- 0
	lab[none] <- "none"

	dp <- data.frame(
		hhid = paste(rp$zd, rp$menage, sep = "_"),
		field = rp$V00,
		parcel = rp$V02,
		fertilizer_amount_kg = amt,
		N_kg = n_kg,
		fertilizer_type = lab,
		OM_used = ifelse(rp$V24 == "Oui", TRUE, ifelse(rp$V24 == "Non", FALSE, NA)),
		biocide_used = ifelse(rp$V32 == "Oui", TRUE, ifelse(rp$V32 == "Non", FALSE, NA)),
		stringsAsFactors = FALSE
	)
	pkey <- paste(dp$hhid, dp$parcel)
	pdup <- pkey %in% pkey[duplicated(pkey)]
	dp <- dp[!pdup, ]
	dg <- dg[!paste(dg$hhid, dg$parcel) %in% pkey[pdup], ]

	share <- rc$Y05 / 100
	share[!is.na(rc$Y03) & rc$Y03 == "Pure" & is.na(share)] <- 1
	share[share <= 0 | share > 1] <- NA
	dcrop <- data.frame(
		hhid = paste(rc$zd, rc$menage, sep = "_"),
		parcel = rc$Y02,
		crop_label = rc$Y04B,
		province = rc$province,
		share = share,
		prod_kg = prod,
		variety_type = ifelse(rc$Y06 == "Locales", "local", ifelse(grepl("^Améliorées", rc$Y06), "improved", NA)),
		stringsAsFactors = FALSE
	)

	d <- merge(dcrop, dp, by = c("hhid", "parcel"), all.x = TRUE)
	d <- merge(d, dg, by = c("hhid", "parcel"), all.x = TRUE)
	d$crop <- crop_key$crop[match(d$crop_label, crop_key$label)]
	d$yield_part <- crop_key$yield_part[match(d$crop_label, crop_key$label)]
	stopifnot(!any(is.na(d$crop)))

	d$crop_area <- d$field_size * d$share
	d$yield <- d$prod_kg / d$crop_area
	d$fertilizer_amount <- d$fertilizer_amount_kg / d$field_size
	d$N_fertilizer <- d$N_kg / d$field_size
	d$P_fertilizer <- ifelse(!is.na(d$fertilizer_type) & d$fertilizer_type %in% c("none", "urea"), 0, NA)
	d$K_fertilizer <- d$P_fertilizer

	d$adm1 <- geo$adm1[match(d$province, geo$province)]
	d$adm2 <- geo$adm2[match(d$province, geo$province)]
	d$longitude <- geo$longitude[match(d$province, geo$province)]
	d$latitude <- geo$latitude[match(d$province, geo$province)]
	d$geo_uncertainty <- geo$geo_uncertainty[match(d$province, geo$province)]
	d$geo_source <- "GADM 4.1, adm2"
	d$geo_from_source <- FALSE
	d$country <- "Burkina Faso"
	d$on_farm <- TRUE
	d$is_survey <- TRUE
	d$yield_isfresh <- NA
	d$plot_id <- as.character(d$parcel)
	d$field_id <- ifelse(is.na(d$field), NA, paste(d$field, d$parcel, sep = "_"))
	d$intercropped <- FALSE
	d$intercrops <- NA_character_
	key <- paste(d$hhid, d$plot_id)
	for (k in unique(key)) {
		i <- which(key == k)
		crops <- unique(d$crop[i])
		crops <- crops[!is.na(crops)]
		if (length(crops) > 1) {
			d$intercropped[i] <- TRUE
			for (j in i) {
				d$intercrops[j] <- paste(setdiff(crops, d$crop[j]), collapse = ";")
			}
		}
	}
	d$trial_id <- make.unique(paste(d$hhid, d$plot_id, d$crop, sep = "_"))

	keep <- c("trial_id", "hhid", "plot_id", "field_id", "country", "adm1", "adm2", "longitude", "latitude", "geo_from_source", "geo_uncertainty", "geo_source", "crop", "yield_part", "variety_type", "field_size", "yield", "fertilizer_amount", "N_fertilizer", "P_fertilizer", "K_fertilizer", "fertilizer_type", "OM_used", "biocide_used", "intercropped", "intercrops", "on_farm", "is_survey", "yield_isfresh")
	d <- d[, keep]
	stopifnot(!anyDuplicated(d$trial_id))

	carobiner::write_files(path, meta, d, notes = notes, issues = issues)
}
