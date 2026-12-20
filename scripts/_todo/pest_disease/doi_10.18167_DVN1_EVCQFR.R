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
	Title says 1996 but Date/Annee include 1996-10-23, 1996-11-01 and 1997-08-01.
	DOC.txt \"23 septembre - 5 octobre 2018\" line does not match data dates (likely typo).
	Region coordinates are town/midpoint centers with 30-50 km uncertainty; author should refine.
	"

	notes <- "
	Missing: yield, yield_moisture, yield_part, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date
	110 cotton weed surveys in three Guinean cotton regions (1996-1997); species names from Origine sheet.
	1-9 abundance scores converted to % cover per DOC.
	Not processed: jour_de_mission, Observation_du_jour, Climat (constant tropical), Type_culture (same as Culture_origine).
	Not processed: Meta Donnees and FLO/FAC/PA-FLO .txt exports (duplicates).
	"

	uri <- "doi:10.18167/DVN1/EVCQFR"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=2,
		data_organization = "CIRAD",
		publication = NA,
		project = "PCGK; PCK",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "weed_cover;weed_species;weed_species_cover",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 95,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "GUI-MAR-1996-COT-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet = "Facteurs")
	r2 <- carobiner::read.excel(f, sheet = "Floristique")
	r3 <- carobiner::read.excel(f, sheet = " Guin\u00e9e 1996 1997 Origine", col_names = FALSE)

	get_row <- function(label) trimws(as.character(unname(unlist(r1[r1[[1]] == label, -1]))))

	# 1-9 abundance scale -> % cover (GUI-MAR-1996-COT-AD-DOC.txt)
	cover <- c(1, 7, 15, 30, 50, 70, 85, 93, 100)
	stage_map <- c("deb-cycle" = "early cycle", "fin-cycle" = "late cycle")
	irr <- tolower(get_row("Irrigation"))
	enh <- as.integer(as.numeric(get_row("Note_globale")))

	d <- data.frame(
		trial_id = names(r1)[-1],
		date = as.character(as.Date(as.numeric(get_row("Date")), origin = "1899-12-30")),
		country = "Guinea",
		location = carobiner::fix_name(get_row("Lieu"), "title"),
		crop = "cotton",
		growth_stage = unname(stage_map[tolower(get_row("Epoque/cycle"))]),
		weed_cover = cover[match(enh, 1:9)],
		irrigated = irr %in% c("inonde", "inond\u00e9"),
		irrigation_method = ifelse(irr %in% c("inonde", "inond\u00e9"), "flood", "none"),
		stress = "weeds",
		intercropped = FALSE,
		on_farm = TRUE,
		is_survey = TRUE
	)

	geo <- data.frame(
		location = carobiner::fix_name(c("Koundara-Gaoual", "Kankan", "Dabola"), "title"),
		adm1 = c("Bok\u00e9", "Kankan", "Faranah"),
		latitude = c(12.1167, 10.3854, 10.7433),
		longitude = c(-13.2500, -9.3057, -11.1078),
		geo_uncertainty = c(50000, 30000, 30000),
		geo_source = c(
			"Midpoint of Koundara and Gaoual (Boke, Guinea)",
			"Kankan town center (Guinea)",
			"Dabola town center (Guinea)"
		),
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)

	# Full species names and families from the Origine sheet (col 4 = code, col 3 = species, col 2 = family)
	i <- which(!is.na(r3[[4]]) & grepl("^[A-Z]{3,5}", trimws(as.character(r3[[4]]))))
	spp <- data.frame(
		code = trimws(as.character(r3[[4]][i])),
		weed_species = trimws(as.character(r3[[3]][i])),
		weed_family = trimws(as.character(r3[[2]][i]))
	)

	score <- as.matrix(r2[, -1])
	j <- which(!is.na(score) & score > 0, arr.ind = TRUE)
	long <- data.frame(
		trial_id = colnames(score)[j[, "col"]],
		code = trimws(as.character(r2[[1]][j[, "row"]])),
		weed_species_cover = cover[as.integer(score[j])]
	)
	long <- merge(long, spp, by = "code", all.x = TRUE, sort = FALSE)
	long$code <- NULL

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
