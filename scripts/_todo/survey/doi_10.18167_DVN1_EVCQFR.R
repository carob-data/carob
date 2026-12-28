# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# weed_family: botanical family of the weed species

carob_script <- function(path) {

"
Weed survey in cotton crop in Guinea (1996)

Characterization of weed flora of cotton crop in Guinea in 1996, within the framework of the projects PCGK (Projet Coton Gaoual - Koundara) and PCK (Projet Coton Kankan). Abundance index rating 1-9. This dataset covers 110 plant surveys for 158 weed species.
"

issues <- "
	Title says 1996, but 71 of the 110 surveys are from August 1997
	The documentation gives the period as 23 September to 5 October 2018, which can't be right
	Coordinates are for the towns, not for the fields; Koundara-Gaoual is the midpoint of two towns
"

notes <- "
	Weed cover is the mid-class cover of the scores of 1 to 9
	Each date in the source covers several days of field work, therefore only year and month are given
	NOT PROCESSED: day of the mission, sequence number of the survey on that day, climate
"

	uri <- "doi:10.18167/DVN1/EVCQFR"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "CIRAD",
		publication = NA,
		project = "PCGK;PCK",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "weed_cover;weed_species;weed_species_cover",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 100
	)

	f <- ff[basename(ff) == "GUI-MAR-1996-COT-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet="Facteurs", col_types="text")
	r2 <- carobiner::read.excel(f, sheet="Floristique")

	# Facteurs has the surveys in columns and the variables in rows
	r <- data.frame(t(r1[,-1]))
	colnames(r) <- trimws(r1[[1]])
	r3 <- carobiner::read.excel(f, sheet=" Guinée 1996 1997 Origine", col_names=FALSE)

	# mid-class cover (%) of the abundance scores 1 to 9 (Méta Données)
	cover <- c(1, 7, 15, 30, 50, 70, 85, 93, 100)

	d <- data.frame(
		trial_id = colnames(r1)[-1],
		country = "Guinea",
		location = r$Lieu,
		date = format(as.Date(as.numeric(r$Date), origin="1899-12-30"), "%Y-%m"),
		crop = "cotton",
		growth_stage = c("deb-cycle"="early cycle", "fin-cycle"="late cycle")[tolower(r[["Epoque/cycle"]])],
		weed_cover = cover[as.numeric(r$Note_globale)],
		irrigated = FALSE,
		irrigation_method = "none",
		stress = "weeds",
		intercropped = FALSE,
		on_farm = TRUE,
		is_survey = TRUE
	)

	geo <- data.frame(
		location = c("Koundara-Gaoual", "Kankan", "Dabola"),
		adm1 = c("Boké", "Kankan", "Faranah"),
		latitude = c(12.1167, 10.3854, 10.7433),
		longitude = c(-13.2500, -9.3057, -11.1078),
		geo_uncertainty = c(50000, 30000, 30000),
		geo_source = c("Midpoint of Koundara and Gaoual", "Kankan town center", "Dabola town center"),
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by="location", all.x=TRUE)

	score <- as.matrix(r2[,-1])
	i <- which(score > 0, arr.ind=TRUE)
	long <- data.frame(
		trial_id = colnames(score)[i[,2]],
		code = trimws(r2[[1]][i[,1]]),
		weed_species_cover = cover[score[i]]
	)

	# family, name and code of the species, without the authors of the name
	i <- which(r3[[4]] %in% r2[[1]])
	spp <- data.frame(
		code = r3[[4]][i],
		weed_species = sub("^(\\S+ \\S+( (var\\.|subsp\\.) \\S+)?).*$", "\\1", trimws(r3[[3]][i])),
		weed_family = trimws(r3[[2]][i])
	)
	long <- merge(long, spp, by="code", all.x=TRUE)
	long$code <- NULL

	# spelling, as in the sister datasets
	typos <- c("Ceiba pentendra"="Ceiba pentandra", "Schwenkia americana"="Schwenckia americana",
		"Alyssicarpus ovalifolius"="Alysicarpus ovalifolius",
		"Clerodendron sp"="Clerodendrum sp",
		"Commelina forskalaei"="Commelina forskaolii")
	i <- long$weed_species %in% names(typos)
	long$weed_species[i] <- typos[long$weed_species[i]]
	long$weed_species <- gsub(" sp[0-9]*$", " sp.", long$weed_species)

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
