# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# pest_incidence_percentage: percentage of the plants or tubers affected by the pest.

## NEW VALUES
# disease: soft rot, dry rot, wet rot, potato wart, black dot, potato mop-top virus

carob_script <- function(path) {

"
Replication data for: Pests and diseases affecting potato landraces and bred varieties grown in Peru under indigenous farming system

The major pests and diseases were identified and quantified on thirteen potato landraces and three bred varieties cultivated in Peru. Late blight (Phytophthora infestans) was the primary biotic constraint affecting plants before flowering with an average severity of 24%. No other pathogens caused severe foliar disease, but black scurf (Rhizoctonia solani) was relatively common on tubers of some genotypes with incidence ranging from 4.30 to 33.33%. The viruses most generally considered important in potato seed degeneration, PVY and PLRV, were extremely rare, with 1.11 and 0.12 % incidence, respectively. Other viruses considered mild, such as PVX and PVS, were more common, with incidence of 28.23 and 22.29 %, respectively. Potato flea beetle (Epitrix spp.), potato leaf beetle (Diabrotica spp.) and Andean potato weevil (Premnotrypes spp.) were common, with incidence of 28.14, 18.75 and 13.61%, respectively. Potato landraces known as Ishkupuru, Lengua de vaca, Chaulina, Chaulina Tajacaja and Negro cayash were identified as potentially resistant to P. infestans.
"

issues <- "
	In the four fields with a code starting with K (286 plants) all pest and disease columns are shifted
	one column to the right, because an extra plant number was inserted in the first of them.
	The field codes (CC, KL1, KL2, KPP, KT, QA, QC, QE, QJ) have no key to the nine sets of coordinates.
	The flea and leaf beetle incidence columns appear to be interchanged in the fields QA, QC and QJ.
	The variety names were not standardized by the authors (Huayro Rojo / Huayro rojo).
	One plant (field QA) has 8 tubers with black dot out of 3 tubers harvested; that incidence is set to NA.
"

notes <- "
	The 736 surveyed plants in 9 farmer fields and the 48 plots of the variety trial are in one file.
	The shift in the K fields was found with checks that fail without it: the number of affected tubers
	never exceeds the number of tubers harvested, severity agrees with incidence, and the variety means
	then match those in the paper. The leaf beetle severity and black dot severity of these fields are
	set to NA because the shift leaves no value for them.
	hhid is the code of the field, as each of the nine fields belongs to another farmer.
	The coordinates are the mean of the nine fields (3 km apart), with the distance as geo_uncertainty.
	Tuber incidence is the number of affected tubers as a percentage of the tubers harvested.
	The severity of the fungicide-free variety trial was measured 14 times; planting date is the first
	evaluation date minus the days after planting.
	MISSING: yield, fertilizer, irrigation, planting and harvest dates of the farmer fields.
	The paper (Perez et al. 2015, Rev. Latinoam. de la Papa 19(2):29-41, hdl:10568/69210) has no DOI.
	NOT PROCESSED: number of tubers harvested per plant (the number of plants per area is not known).
"

	uri <- "doi:10.21223/P3/B6ACYT"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP;UNHEVAL;UNDAC",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "disease_severity;disease_incidence;pest_severity;AUDPC;rAUDPC",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "Data_pests_and_diseases_incidence.xls"]

	## survey of 736 plants in 9 farmer fields
	r <- carobiner::read.excel(f, sheet=" Database incidence & severity")
	vars <- names(r)[5:43]
	# the K fields have an extra plant number in the first of these columns
	K <- grepl("^K", r[["Place code"]])
	r[K, vars[-39]] <- r[K, vars[-1]]
	r[K, vars[39]] <- NA
	r[K, "SFPotato leaf beetle"] <- NA

	variety <- gsub("rojo", "Rojo", gsub("puru", "Puru", gsub("shuito", "Shuito", trimws(r$Variety))))
	ntuber <- r[["Tuber number harvested"]]

	d <- data.frame(
		record_id = 1:nrow(r),
		# each field belongs to another farmer
		hhid = r[["Place code"]],
		plot_id = paste(r[["Place code"]], r[["Sample plant/variety"]]),
		variety = variety,
		treatment = "none",
		is_survey = TRUE,
		on_farm = TRUE,
		trial_id = "Yanacancha_survey_2009",
		adm2 = "Pasco",
		adm3 = "Yanacancha",
		# mean of the coordinates of the 9 fields in Fields_Geographic_locations
		latitude = -10.6287,
		longitude = -76.1672,
		geo_uncertainty = 3000,
		geo_from_source = TRUE,
		elevation = 3900,
		# evaluated once, just before flowering
		planting_date = "2009",
		harvest_date = "2010"
	)

	# one row per plant and organism; the foliage was scored once before flowering,
	# the tubers at harvest. SF/IF are foliar severity (%) and presence, IT the number
	# of affected tubers and ST the percentage of the tuber surface that is damaged
	foliar <- function(org, nm, is_pest) {
		x <- data.frame(
			record_id = d$record_id,
			timing = "before flowering",
			severity = as.character(r[[paste0("SF", nm)]]),
			incidence = as.character(100 * r[[paste0("IF", nm)]])
		)
		x[[ifelse(is_pest, "pest_species", "disease")]] <- org
		x
	}
	# the column for the percentage of tuber tissue affected by powdery scab is named "scarf"
	tuber <- function(org, nm, is_pest, stnm=nm) {
		x <- data.frame(
			record_id = d$record_id,
			timing = "at harvest",
			severity = as.character(r[[paste0("ST", stnm)]]),
			incidence = as.character(round(100 * r[[paste0("IT", nm)]] / ntuber, 1))
		)
		x[[ifelse(is_pest, "pest_species", "disease")]] <- org
		x
	}
	virus <- function(org, nm) {
		data.frame(
			record_id = d$record_id,
			timing = "at harvest",
			incidence = as.character(100 * r[[paste0("IF", nm)]]),
			disease = org
		)
	}

	dlong <- carobiner::bindr(
		foliar("potato late blight", "Late Blight", FALSE),
		foliar("early blight", "Early Blight", FALSE),
		foliar("Andean potato weevil", "APW", TRUE),
		foliar("flea beetle", "Potato flea beetle", TRUE),
		foliar("leaf beetle", "Potato leaf beetle", TRUE),
		tuber("soft rot", "Soft rot", FALSE),
		tuber("potato late blight", "Late blight tuber rot", FALSE),
		tuber("Andean potato weevil", "APW", TRUE),
		tuber("black scurf", "Black scarf", FALSE),
		tuber("dry rot", "Dry rot", FALSE),
		tuber("wet rot", "Wet rot", FALSE),
		tuber("powdery scab", "Powdery scab", FALSE, "Powdery scarf"),
		tuber("potato wart", "Wart", FALSE),
		tuber("flea beetle", "Potato flea beetle", TRUE),
		tuber("black dot", "Black dot", FALSE),
		virus("potato virus X", "PVX"),
		virus("potato virus Y", "PVY"),
		virus("potato leafroll virus", "PLRV"),
		virus("potato virus S", "PVS"),
		virus("Andean potato latent virus", "APLV"),
		virus("Andean potato mottle virus", "APMoV"),
		virus("potato mop-top virus", "PMTV")
	)
	dlong$disease_severity <- ifelse(is.na(dlong$pest_species), dlong$severity, NA)
	dlong$pest_severity <- ifelse(is.na(dlong$pest_species), NA, dlong$severity)
	dlong$disease_incidence <- ifelse(is.na(dlong$pest_species), dlong$incidence, NA)
	dlong$pest_incidence_percentage <- ifelse(is.na(dlong$pest_species), NA, dlong$incidence)
	dlong$severity <- NULL
	dlong$incidence <- NULL
	# one plant has more tubers with black dot than tubers harvested
	dlong$disease_incidence[which(as.numeric(dlong$disease_incidence) > 100)] <- NA
	dlong <- dlong[rowSums(!is.na(dlong[c("disease_severity", "pest_severity", "disease_incidence", "pest_incidence_percentage")])) > 0, ]

	## variety trial for late blight resistance
	r2 <- carobiner::read.excel(f, sheet="Screening for LB resistance", col_names=FALSE)
	# the first four rows are the header
	h <- as.character(unlist(r2[2, ]))
	ev <- grep(" Ev$", h)
	dates <- as.Date(as.numeric(unlist(r2[3, ev])), origin="1899-12-30")
	DAP <- as.integer(unlist(r2[4, ev]))
	r2 <- r2[-c(1:5), ]
	r2 <- r2[!is.na(r2[[2]]), ]

	d2 <- data.frame(
		record_id = nrow(d) + (1:nrow(r2)),
		hhid = "trial",
		variety = trimws(r2[[2]]),
		rep = as.integer(r2[[1]]),
		is_survey = FALSE,
		on_farm = FALSE,
		trial_id = "Gochachupan_screening_2013",
		adm2 = "Pasco",
		adm3 = "Paucartambo",
		location = "Gochachupan",
		latitude = -10.736311,
		longitude = -75.800247,
		geo_from_source = TRUE,
		elevation = 3673,
		planting_date = as.character(dates[1] - DAP[1]),
		row_spacing = 90,
		plant_spacing = 35,
		# percentage-days divided by 100
		AUDPC = as.numeric(r2[[grep("^AUDPC$", h)]]) / 100,
		rAUDPC = as.numeric(r2[[grep("^rAUDPC$", h)]])
	)
	d2$treatment <- d2$variety

	sev <- lapply(seq_along(ev), function(i) {
		data.frame(
			record_id = d2$record_id,
			order = i,
			date = as.character(dates[i]),
			DAP = DAP[i],
			disease = "potato late blight",
			disease_severity = as.character(r2[[ev[i]]])
		)
	})
	dlong <- carobiner::bindr(dlong, do.call(rbind, sev))

	d <- carobiner::bindr(d, d2)
	d$country <- "Peru"
	d$adm1 <- "Pasco"
	d$crop <- "potato"

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
