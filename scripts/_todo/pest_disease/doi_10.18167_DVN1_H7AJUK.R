# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# bunds: field water-retention bunding (none, bunds, paddy bunds)
# field_age: years of cultivation (from an.culture; mixed numeric/class text)

## NEW VALUES
# soil_type: local karal soil names (harde, baleewal, luggere, sadoore, mbuluwol, ...)

carob_script <- function(path) {

"
Weed surveys in muskwari sorghum in Northern Cameroon (1999)

Study of the weed flora of flood sorghum (Muskwari) in the karal soil areas in Northern Cameroon, within the framework of the PRASAC project. Abundance index rating 1-9. This dataset covers 52 plant surveys for 64 weed species.
"

	issues <- "
	Facteurs Annee is a corrupted Excel auto-fill (1999-2050); real dates from the date row (1999-2000).
	Lieu \"Sjapai\" corrected to Djapai (matches village code Dj in Meta Donnees).
	Floristique STRLU remapped to Striga asiatica (STRAS synonym Striga lutea in Donnee originales).
	Village coordinates are centers with 5 km uncertainty; author should verify.
	inondation2 code \"no\" left as NA for flood/flooded (meaning unclear vs n/o).
	"

	notes <- "
	Missing: yield, yield_moisture, yield_part, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date
	52 muskwari (flood-recession sorghum) weed surveys on karal vertisols near Maroua (1999-2000).
	Striga recorded as weed_species in long (not pest_*). 1-9 abundance -> % cover per DOC.
	Not processed: Annee (corrupted), Type_culture (constant vivrier), Climat (constant tropical-sec).
	Not processed: village/code_karal/code_simple_karal/an.culture2/code date (redundant), free-text inondation.
	Not processed: Meta Donnees and FLO/FAC/PA-FLO .txt exports (duplicates).
	"

	uri <- "doi:10.18167/DVN1/H7AJUK"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=3, minor=1,
		data_organization = "CIRAD",
		publication = NA,
		project = "PRASAC",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "weed_cover;weed_species;weed_species_cover",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 90,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "CAM-MAR-1999-MSK-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet = "Facteurs")
	r2 <- carobiner::read.excel(f, sheet = "Floristique")
	r3 <- carobiner::read.excel(f, sheet = "Donn\u00e9e originales", col_names = FALSE)

	get_row <- function(label) trimws(as.character(unname(unlist(r1[r1[[1]] == label, -1]))))

	# 1-9 abundance scale -> % cover (CAM-MAR-1999-MSK-AD-DOC.txt)
	cover <- c(1, 7, 15, 30, 50, 70, 85, 93, 100)

	loc <- get_row("Lieu")
	loc[loc == "Sjapai"] <- "Djapai"

	pos_map <- c(s = "upper slope", m = "middle slope", b = "lower slope")
	bund_map <- c(n = "none", o = "bunds", p = "paddy bunds")
	irr <- tolower(get_row("Irrigation"))
	inond2 <- tolower(get_row("inondation2"))
	wsol <- tolower(get_row("Wsol"))
	enh <- as.integer(as.numeric(get_row("Enherbement")))

	d <- data.frame(
		trial_id = names(r1)[-1],
		plot_id = as.character(as.integer(as.numeric(get_row("parcelle")))),
		date = as.character(as.Date(as.numeric(get_row("date")), origin = "1899-12-30")),
		country = "Cameroon",
		adm1 = "Extr\u00eame-Nord",
		location = carobiner::fix_name(loc, "title"),
		crop = "sorghum",
		soil_type = get_row("type_karal"),
		landscape_position = unname(pos_map[tolower(get_row("position"))]),
		land_prep_method = ifelse(wsol == "o", "tillage", ifelse(wsol == "n", "none", NA_character_)),
		bunds = unname(bund_map[tolower(get_row("diguettes"))]),
		field_age = get_row("an.culture"),
		weed_cover = cover[match(enh, 1:9)],
		irrigated = irr %in% c("inonde", "inond\u00e9"),
		irrigation_method = ifelse(irr %in% c("inonde", "inond\u00e9"), "flood", "none"),
		flooded = ifelse(inond2 == "o", TRUE, ifelse(inond2 == "n", FALSE, NA)),
		flood = ifelse(inond2 == "o", TRUE, ifelse(inond2 == "n", FALSE, NA)),
		stress = "weeds",
		intercropped = FALSE,
		on_farm = TRUE,
		is_survey = TRUE
	)

	geo <- data.frame(
		location = carobiner::fix_name(c("Balaza", "Diguir", "Dargala", "Gawel", "Djapai", "Salak"), "title"),
		latitude = c(10.6923, 10.7183, 10.5273, 10.4101, 10.4333, 10.4558),
		longitude = c(14.4752, 14.5035, 14.6034, 14.0999, 14.3167, 14.2541),
		geo_uncertainty = 5000,
		geo_source = "Village center (Maroua area, Far North Cameroon)",
		geo_from_source = FALSE
	)
	d <- merge(d, geo, by = "location", all.x = TRUE, sort = FALSE)

	# Species lookup from Donnee originales (col 2 = code, col 1 = botanical name)
	i <- which(!is.na(r3[[2]]) & !is.na(r3[[1]]))
	spp <- data.frame(
		code = trimws(as.character(r3[[2]][i])),
		weed_species = trimws(as.character(r3[[1]][i]))
	)
	spp$code[spp$code == "STRAS"] <- "STRLU"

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
