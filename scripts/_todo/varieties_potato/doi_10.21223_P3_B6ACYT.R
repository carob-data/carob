# R script for "carob"
# license: GPL (>=3)

## NOTES
# Screening sheet planting date is derived from evaluation dates minus DAP; AUDPC is divided by 100 to fraction-days.
# Incidence sheet has one row per sampled plant with IFLate Blight (0/1) mapped to 0/100% incidence.

## ISSUES
# Fields_Geographic_locations (Quinua, Quichas, Candelaria, Gochachupan; DMS without hemisphere) has no crosswalk to incidence Place codes (CC, KL1, KL2, KPP, KT, QA, QC, QE, QJ), so coordinates are omitted.
# SFLate Blight on the incidence sheet has 26 values > 100 (101..126 in KL2) and sequential +1 increments on IFLate Blight = 0 rows (likely Excel autofill); kept as recorded for author review.

## NEW
# place_code_: incidence locality code.
# tuber_number_: tuber number harvested per plant (count, not yield).

## NOT PROCESSED
# Data_pests_and_diseases_incidence.xls (Database incidence & severity): early blight, weevil, flea/leaf beetle, Rhizoctonia, virus, and tuber-rot columns (visual estimations without clear units).
# Data_pests_and_diseases_incidence.xls (Fields_Geographic_locations): coordinates and plot areas (no crosswalk to place_code_).
# Data_dictionary.xls: codebook.


carob_script <- function(path) {

"
Replication data for: Pests and diseases affecting potato landraces and bred varieties grown in Peru under indigenous farming system

The major pests and diseases were identified and quantified on thirteen potato landraces and three bred varieties cultivated in Peru. Late blight (Phytophthora infestans) was the primary biotic constraint affecting plants before flowering with an average severity of 24%. No other pathogens caused severe foliar disease, but black scurf (Rhizoctonia solani) was relatively common on tubers of some genotypes with incidence ranging from 4.30 to 33.33%. The viruses most generally considered important in potato seed degeneration, PVY and PLRV, were extremely rare, with 1.11 and 0.12 % incidence, respectively. Other viruses considered mild, such as PVX and PVS, were more common, with incidence of 28.23 and 22.29 %, respectively. Potato flea beetle (Epitrix spp.), potato leaf beetle (Diabrotica spp.) and Andean potato weevil (Premnotrypes spp.) were common, with incidence of 28.14, 18.75 and 13.61%, respectively. Potato landraces known as Ishkupuru, Lengua de vaca, Chaulina, Chaulina Tajacaja and Negro cayash were identified as potentially resistant to P. infestans.
"

	uri <- "doi:10.21223/P3/B6ACYT"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=3,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "compilation",
		treatment_vars = "variety",
		response_vars = "AUDPC;rAUDPC;disease_severity;disease_incidence",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 50,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "Data_pests_and_diseases_incidence.xls"]
	txt <- function(x) {
		z <- trimws(as.character(x))
		z[!nzchar(z) | z == "NA"] <- NA_character_
		z
	}

	r1 <- as.data.frame(carobiner::read.excel(f, sheet="Screening for LB resistance", col_names=FALSE))
	lab <- txt(unlist(r1[2, ]))
	ev <- which(grepl("^[0-9]+ Ev$", lab))
	dap <- as.integer(as.numeric(txt(unlist(r1[4, ev]))))
	when <- as.Date(as.numeric(txt(unlist(r1[3, ev]))), origin="1899-12-30")
	plant <- format(when - dap, "%Y-%m-%d")
	planting <- if (length(unique(plant)) == 1) plant[1] else NA_character_
	audpc_col <- which(lab == "AUDPC")[1]
	raudpc_col <- which(lab == "rAUDPC")[1]

	body <- r1[6:nrow(r1), ]
	variety <- txt(body[[2]])
	keep <- !is.na(variety)
	body <- body[keep, ]
	variety <- variety[keep]
	d1 <- data.frame(
		variety = variety,
		rep = as.integer(as.numeric(txt(body[[1]]))),
		treatment = variety,
		trial_id = "late_blight_screening",
		planting_date = planting,
		AUDPC = as.numeric(txt(body[[audpc_col]])) / 100,
		rAUDPC = as.numeric(txt(body[[raudpc_col]])),
		country = "Peru",
		crop = "potato",
		pathogen = "Phytophthora infestans",
		on_farm = NA,
		is_survey = FALSE
	)
	d1$record_id <- seq_len(nrow(d1))
	longs <- lapply(seq_along(ev), function(i) {
		j <- ev[i]
		sev <- as.numeric(txt(body[[j]]))
		keep_s <- !is.na(sev)
		data.frame(
			record_id = d1$record_id[keep_s],
			order = i,
			date = format(when[i], "%Y-%m-%d"),
			DAP = dap[i],
			disease = "potato late blight",
			disease_severity = as.character(sev[keep_s]),
			severity_scale = "0-100",
			disease_incidence = NA_character_
		)
	})
	dlong1 <- do.call(rbind, longs)
	dlong1$record_id <- as.integer(dlong1$record_id)
	dlong1$DAP <- as.integer(dlong1$DAP)

	r2 <- as.data.frame(carobiner::read.excel(f, sheet=" Database incidence & severity", na=c("", "NA")))
	affected <- as.numeric(r2[["IFLate Blight"]])
	sf_sev <- as.numeric(r2[["SFLate Blight"]])
	d2 <- data.frame(
		variety = txt(r2$Variety),
		rep = NA_integer_,
		treatment = txt(r2$Variety),
		trial_id = "field_incidence",
		planting_date = NA_character_,
		AUDPC = NA_real_,
		rAUDPC = NA_real_,
		country = "Peru",
		crop = "potato",
		pathogen = "Phytophthora infestans",
		on_farm = TRUE,
		is_survey = FALSE,
		place_code_ = txt(r2[["Place code"]]),
		tuber_number_ = as.numeric(r2[["Tuber number harvested"]])
	)
	keep2 <- !is.na(d2$variety)
	d2 <- d2[keep2, ]
	affected <- affected[keep2]
	sf_sev <- sf_sev[keep2]
	d1$place_code_ <- NA_character_
	d1$tuber_number_ <- NA_real_
	d2$record_id <- seq_len(nrow(d2)) + nrow(d1)
	dlong2 <- data.frame(
		record_id = as.integer(d2$record_id),
		order = 1L,
		date = NA_character_,
		DAP = NA_integer_,
		disease = "potato late blight",
		disease_severity = ifelse(is.na(sf_sev), NA_character_, as.character(sf_sev)),
		severity_scale = NA_character_,
		disease_incidence = ifelse(is.na(affected), NA_character_, ifelse(affected == 1, "100", ifelse(affected == 0, "0", NA_character_)))
	)
	dlong2 <- dlong2[!is.na(dlong2$disease_severity) | !is.na(dlong2$disease_incidence), ]
	dlong <- rbind(dlong1, dlong2)
	d <- rbind(d1, d2)
	rownames(d) <- NULL
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long=dlong)
}
