# R script for "carob"
# license: GPL (>=3)

## NOTES
# Planting date is derived as LB1 date minus 92 DAP from 03_Crop managment.
# Workbook AUDPC used intervals (6, 18, 18) instead of actual DAP intervals (6, 14, 18 from 92, 98, 112, 130 DAP) while dividing by 3800, inflating rAUDPC to 1.07 on Testigo and setting 26 "Muerta" rows to 0; both AUDPC (fraction-days) and rAUDPC are recomputed from LB1-LB4 and actual DAPs.
# TTWP_gr is omitted because it equals TTWP_Kg * 1000 across all rows.

## ISSUES
# No plot area or plant spacing (3-hill plots), so tuber weight and number cannot be expressed per ha; no fertilizer rate or harvest date.
# Some LB2-LB4 cells are "Muerta" (dead plants); these scores are set to NA and AUDPC/rAUDPC are NA for those plots.
# The description mentions three control varieties, but the field book has only one control row ("Testigo"), without a variety name.

## NOT PROCESSED
# TNTP, TTWP_gr, TTWP_Kg: tuber number and weight per 3-hill plot (see ISSUES).
# Tuber skin/flesh color and shape codes; crop-management product names (no dates or doses for the sprays).
# 04_Data_dictionary_HERLB_ECU_2023_Lateblight_StaCatalina.xlsx: codebook.

carob_script <- function(path) {

"
Dataset for: Open field assessment for late blight evaluation in HERLB population (First trial_Ecuador)

29 families  potato  were exposed to late blight under natural infection in Quito, Eucador (3050 masl Quito-Ecuador) during the rainy season in 2023. Statistical Augmented row-column design without replication of 3 hill plots was properly established, three varieties with known late blight response were included as controls. After 40 days after planting (DAP), the percentage of leaf area affected by late blight infection was recorded by plot throughout the season to subsequently compute the area under the disease progress curve (AUDPC).
"

	uri <- "doi:10.21223/YN202C"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP; INIAP",
		publication = NA,
		project = NA,
		design = "augmented row-column",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "AUDPC;rAUDPC;disease_severity",
		notes = NA,
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-09",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.5",
		carob_completion = 90,
		carob_effort = 2
	)

	num <- function(x) {
		z <- trimws(as.character(x))
		ok <- !is.na(z) & grepl("^-?[0-9]+(\\.[0-9]+)?$", z)
		out <- rep(NA_real_, length(z))
		out[ok] <- as.numeric(z[ok])
		out
	}

	f1 <- ff[basename(ff) == "01_Fieldbook_HERLB_ECU_2023_Lateblight_StaCatalina.xlsx"]
	r1 <- carobiner::read.excel(f1, na=c("", "NA", "-"))
	f2 <- ff[basename(ff) == "02_Material list_HERLB_ECU_2023_Lateblight_StaCatalina.xlsx"]
	r2 <- carobiner::read.excel(f2, na=c("", "NA", "-"))
	f3 <- ff[basename(ff) == "03_Crop managment_HERLB_ECU_2023_Lateblight_StaCatalina.xlsx"]
	r3 <- carobiner::read.excel(f3)

	lb <- r3[trimws(as.character(r3[["Tipo de Intervención"]])) == "LB1", ]
	fecha <- lb[["Fecha (MM/DD/YYYY)"]][1]
	if (inherits(fecha, "POSIXt") || inherits(fecha, "Date")) {
		fecha <- as.Date(format(fecha, "%Y-%m-%d"))
	} else {
		fecha <- as.Date(fecha)
	}
	planting <- format(fecha - as.integer(lb$DAP[1]), "%Y-%m-%d")

	daps <- c(LB1=NA_integer_, LB2=NA_integer_, LB3=NA_integer_, LB4=NA_integer_)
	for (nm in names(daps)) {
		hit <- r3$DAP[trimws(as.character(r3[["Tipo de Intervención"]])) == nm]
		daps[nm] <- as.integer(hit[1])
	}
	lb1 <- num(r1$LB1)
	lb2 <- num(r1$LB2)
	lb3 <- num(r1$LB3)
	lb4 <- num(r1$LB4)
	dt <- diff(as.numeric(daps))
	audpc <- ((lb1 + lb2) / 2 * dt[1] + (lb2 + lb3) / 2 * dt[2] + (lb3 + lb4) / 2 * dt[3]) / 100
	raudpc <- audpc / sum(dt)

	fam <- trimws(as.character(r1[["CIP Number"]]))
	k1 <- paste(fam, trimws(as.character(r1$segregant)), sep="|")
	k2 <- paste(trimws(as.character(r2[["cip family"]])), trimws(as.character(r2$segregant)), sep="|")
	m <- match(k1, k2)
	variety <- ifelse(!is.na(m), trimws(as.character(r2$id[m])), fam)
	fem <- ifelse(!is.na(m), trimws(as.character(r2$female[m])), NA_character_)
	mal <- ifelse(!is.na(m), trimws(as.character(r2$male[m])), NA_character_)
	ped <- ifelse(!is.na(fem) & !is.na(mal), paste(fem, "x", mal), NA_character_)

	d <- data.frame(
		record_id = seq_len(nrow(r1)),
		plot_id = as.character(r1$numeration),
		variety = variety,
		variety_code = fam,
		female_parent = fem,
		male_parent = mal,
		variety_pedigree = ped,
		treatment = variety,
		crop = "potato",
		country = "Ecuador",
		adm1 = "Pichincha",
		location = "Santa Catalina",
		elevation = 3050,
		latitude = -0.36897,
		longitude = -78.55568,
		geo_from_source = TRUE,
		planting_date = planting,
		harvest_date = as.character(NA),
		trial_id = "SantaCatalina_2023",
		AUDPC = audpc,
		rAUDPC = raudpc,
		pathogen = "Phytophthora infestans",
		stress = "disease",
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = NA,
		N_fertilizer = as.numeric(NA),
		P_fertilizer = as.numeric(NA),
		K_fertilizer = as.numeric(NA),
		yield_part = "tubers",
		yield = NA,
		yield_moisture = NA,
		yield_isfresh = NA
	)
	pieces <- lapply(names(daps), function(nm) {
		data.frame(
			record_id = d$record_id,
			DAP = as.integer(daps[[nm]]),
			disease_severity = {
				z <- trimws(as.character(r1[[nm]]))
				z[z %in% c("-", "", "NA", "Muerta")] <- NA_character_
				z
			},
			severity_scale = "0-100",
			disease = "potato late blight"
		)
	})
	dlong <- do.call(rbind, pieces)
	dlong <- dlong[!is.na(dlong$disease_severity), ]
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long=dlong)
}
