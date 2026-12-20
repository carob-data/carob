# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# study_type: survey vs experiment monitoring (from Type_suivi)
# observation_stage: timing/stage of weed observation (from Observation; French translated)
# slope_class: qualitative slope class (Pente1, Pente2, Pente3)
# field_age: cultivation age class (from Age_parcelle)
# previous_land_use: prior fallow/forest/pasture land cover (from Precedent)
# mulch_used: logical; whether mulch/paillage was explicitly applied

carob_script <- function(path) {

"
Weed survey in upland rice in Northern Viet Nam (1999)

Characterization of weed communities in rain-fed crops on slopes (rice, corn) in the context of the use of cover plants. Northern Viet Nam, Bac Kan Province, Ban Cuon Valley. Study by phytoecological surveys with abundance scale. This dataset covers 363 plant surveys for 113 weed species.
"

	issues <- "
	Mixes phytoecological surveys (200) and trial monitoring (163); Traitement blank for 21 plots.
	Floristique uses EPPO/Bayer codes only (including uncertain ZANSP?); no species-name lookup.
	Ban Cuon coordinates approximate (3 km); author should verify village point.
	Traitement codes (F0-F3, 1 R/2 R, sel, paysan) not fully decoded; kept translated where clear.
	"

	notes <- "
	Missing: yield, yield_moisture, yield_part, N_fertilizer, P_fertilizer, K_fertilizer, planting_date, harvest_date
	363 hillside weed surveys in rainfed upland rice and maize, Ban Cuon Valley, Bac Kan (1999).
	1-9 abundance scores converted to % cover per DOC.
	Not processed: Type_culture (redundant with Culture_origine), Climat (constant subtropical).
	Not processed: Meta Donnees and FLO/FAC/PA-FLO .txt exports (duplicates).
	"

	uri <- "doi:10.18167/DVN1/MDP0H5"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=3,
		data_organization = "CIRAD",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "weed_species;weed_species_cover",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "VIE-STE-1999-RIZ-AD.xlsx"]
	r1 <- carobiner::read.excel(f, sheet = "Facteurs")
	r2 <- carobiner::read.excel(f, sheet = "Floristique")

	get_row <- function(label) {
		x <- trimws(as.character(unname(unlist(r1[r1[[1]] == label, -1]))))
		x[x == ""] <- NA_character_
		x
	}

	crop_map <- c(mais = "maize", riz = "rice")
	topo_map <- c(haut = "upper slope", milieu = "middle slope", bas = "lower slope")
	soil_col_map <- c(brun = "brown", jaune = "yellow", rouge = "red")
	suivi_map <- c("suivi phyto\u00e9co" = "survey", "suivi essais" = "experiment")
	obs_map <- c(
		"Avant nettoyage" = "before clearing",
		"Avant 1er d\u00e9sherbage" = "before 1st weeding",
		"fin de cycle" = "end of cycle",
		"Avant brulis" = "before burning",
		"Obs 1" = "observation 1",
		"Obs 2" = "observation 2",
		"Obs 3" = "observation 3",
		"Obs 4" = "observation 4",
		"Obs 5" = "observation 5",
		"Obs 6" = "observation 6",
		"Milieu 2e cycle" = "mid 2nd cycle",
		"Fin 2e cycle" = "end 2nd cycle",
		"Fin 1e cycle" = "end 1st cycle",
		"Sarclo-buttage 2e cycle" = "weeding-ridging 2nd cycle",
		"Sarclo-buttage 1e cycle" = "weeding-ridging 1st cycle"
	)
	prev_map <- c(
		"F(10 \u00e0 20) non Pou F>20 P" = "fallow 10-20 years or pasture >20 years",
		"Jeune F (<10) ou fort P" = "young fallow <10 years or intensive pasture",
		"F (10 \u00e0 20), bamb, feuill P" = "fallow 10-20 years; bamboo; leafy pasture",
		"F(10 \u00e0 20) nonPouF>20faiblP" = "fallow 10-20 years or weak pasture >20 years",
		"For\u00eat plus de 20 ans, non P" = "forest >20 years; no pasture",
		"P\u00e2turage" = "pasture"
	)
	age_map <- c(
		"3 ans" = "3", "4 ans" = "4", "2 ans" = "2",
		"1\u00e8re ann\u00e9e" = "1", "5-10 ans" = "5-10", "plus de 10 ans" = ">10"
	)
	trt_map <- c(
		"aucun" = "none",
		"mulch" = "mulch",
		"Paillage" = "mulch",
		"Non paillage" = "no mulch",
		"desherb\u00e9" = "weeded",
		"enherb\u00e9" = "weedy",
		"2 R" = "2 R",
		"1 R" = "1 R",
		"sel" = "salt",
		"paysan" = "farmer practice",
		"F3-R" = "F3-R",
		"F3" = "F3",
		"F0" = "F0",
		"F2" = "F2",
		"F1" = "F1"
	)

	trt <- get_row("Traitement")
	trt_low <- tolower(trt)
	irr <- tolower(get_row("Irrigation"))
	obs <- get_row("Observation")
	prev <- get_row("Precedent")
	age <- get_row("Age_parcelle")

	d <- data.frame(
		trial_id = names(r1)[-1],
		plot_id = get_row("Parcelle"),
		date = as.character(as.integer(as.numeric(get_row("Annee")))),
		country = "Vietnam",
		adm1 = "Bac Kan",
		adm2 = "Cho Don",
		adm3 = "Ngoc Phai",
		location = carobiner::fix_name(get_row("Lieu"), "title"),
		latitude = 22.2195,
		longitude = 105.5764,
		geo_uncertainty = 3000,
		geo_source = "Wikipedia (Ban Cuon, Ngoc Phai, Cho Don, Bac Kan)",
		geo_from_source = FALSE,
		crop = unname(crop_map[tolower(get_row("Culture_origine"))]),
		treatment = ifelse(is.na(trt), NA_character_, unname(trt_map[trt])),
		study_type = unname(suivi_map[tolower(get_row("Type_suivi"))]),
		observation_stage = ifelse(obs %in% names(obs_map), unname(obs_map[obs]), obs),
		landscape_position = unname(topo_map[tolower(get_row("Toposequence"))]),
		slope_class = get_row("Pente"),
		soil_color = unname(soil_col_map[tolower(get_row("Type_sol"))]),
		field_age = ifelse(age %in% names(age_map), unname(age_map[age]), age),
		previous_land_use = ifelse(prev %in% names(prev_map), unname(prev_map[prev]), prev),
		mulch_used = ifelse(trt_low %in% c("mulch", "paillage"), TRUE, ifelse(trt_low == "non paillage", FALSE, NA)),
		weeding_done = ifelse(trt_low == "desherb\u00e9", TRUE, ifelse(trt_low == "enherb\u00e9", FALSE, NA)),
		irrigated = irr %in% c("inonde", "inond\u00e9"),
		irrigation_method = ifelse(irr %in% c("inonde", "inond\u00e9"), "flood", "none"),
		stress = "weeds",
		intercropped = FALSE,
		on_farm = TRUE,
		is_survey = TRUE
	)

	# 1-9 abundance scale -> % cover (VIE-STE-1999-RIZ-AD-DOC.txt)
	cover <- c(1, 7, 15, 30, 50, 70, 85, 93, 100)
	score <- as.matrix(r2[, -1])
	j <- which(!is.na(score) & score > 0, arr.ind = TRUE)
	long <- data.frame(
		trial_id = colnames(score)[j[, "col"]],
		weed_species = trimws(as.character(r2[[1]][j[, "row"]])),
		weed_species_cover = cover[as.integer(score[j])]
	)

	carobiner::write_files(path, meta, d, long = long, issues = issues, notes = notes)
}
