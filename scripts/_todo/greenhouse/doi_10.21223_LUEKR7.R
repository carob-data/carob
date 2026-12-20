# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# species_: Solanum species name.
# tuber_weight_: average tuber weight (g, AvTbWg_Cp_g).
# Plus 38 morphological descriptor score columns (ending in _) named after the data dictionary.

carob_script <- function(path) {

"
Dataset for: Morphological  and ecogeographical characterization of potato wild relatives collected in Ecuador

A total of 91 accessions representing eight wild Solanum species (S. acaule, S. albicans, S. albornozii, S. andreanum, S. chilliasense, S.chomatophilum, S. colombianum and S. minutifoliolum) collected and preserved at the National Germplasm Bank, INIAP in Ecuador were comprehensive characterized involved the utilization of 39 morphological descriptors under controlled greenhouse conditions. The data collection spanned various developmental stages of the plants.
"

	issues <- "
	Collection sites of the accessions are not in the fieldbook.
	No fertilizer, irrigation, planting date, harvest date, or plot yield.
	Legend/footnote rows at the bottom of the fieldbook (id is NA) are excluded.
	"

	notes <- "
	Morphological scores for 91 wild potato accessions, recorded in a greenhouse. The abstract names eight Solanum species and 39 descriptors.
	Descriptor columns D1 to D39 follow the dictionary order. The stored names are the dictionary variable names. Scores are the codes in the fieldbook.
	Average tuber weight is the dictionary item AvTbWg_Cp_g, in grams. It is not a yield in kg/ha.
	The dataset geographic coverage is one point at Quito. That point is the place published for the record. It is not a coordinate for each collection site.
	Not processed: 02 and 03 material lists: the same accessions summarized.
	Not processed: Dictionary category labels. The fieldbook codes are kept.
	Not processed: Days and size descriptors are included under their names. They are not converted to dates.
	Not processed: 02_Material_list_Morphological characterization of wild potato_ECU.xlsx: not read. sheet Material_List: Ord, Code, AccNumber, ID, Seed_Source, Genus, Species. Observation records are missing from d until this file is standardized.
	Not processed: 03_Material_List_summary_Morphological characterization of wild potato_ECU.xlsx: not read. sheet Material_List_summary: ord, genus, specie, number of accesions. Observation records are missing from d until this file is standardized.
	"

	uri <- "doi:10.21223/LUEKR7"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP; INIAP",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "plant_growth_habit_",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 75,
		carob_effort = 0
	)

	slug <- function(x) {
		x <- tolower(trimws(as.character(x)))
		x <- gsub("[^a-z0-9]+", "_", x)
		x <- gsub("^_|_$", "", x)
		paste0(x, "_")
	}

	f1 <- ff[basename(ff) == "04_Data_dictionary_Morphological characterization of wild potato_ECU.xlsx"]
	f2 <- ff[basename(ff) == "01_Fieldbook_data_Morphological characterization of wild potato_ECU.xlsx"]
	r1 <- carobiner::read.excel(f1)
	r <- carobiner::read.excel(f2, na=c("", "NA"))
	names(r) <- trimws(names(r))
	vname <- trimws(as.character(r1[["Variable name"]]))
	vname[39] <- "flower_size"
	# Average tuber weight is in grams in the abbreviation AvTbWg_Cp_g
	vname[vname == "Average of tuber weight"] <- "tuber_weight"
	cols <- slug(vname)
	variety <- trimws(as.character(r$id))
	keep <- !is.na(variety) & nzchar(variety)
	r <- r[keep, ]
	variety <- variety[keep]

	d <- data.frame(
		trial_id = "INIAP_wild_potato",
		country = "Ecuador",
		location = "Quito",
		# dataset geographic coverage: one west longitude and one south latitude
		latitude = -0.36897,
		longitude = -78.55568,
		geo_from_source = TRUE,
		crop = "potato",
		variety = variety,
		variety_code = variety,
		treatment = variety,
		record_id = seq_len(nrow(r)),
		species_ = trimws(as.character(r$specie)),
		on_farm = FALSE,
		is_survey = FALSE
	)
	for (i in seq_along(cols)) {
		d[[cols[i]]] <- trimws(as.character(r[[paste0("D", i)]]))
	}
	wt <- d$tuber_weight_
	d$tuber_weight_ <- as.numeric(ifelse(grepl("^[0-9.]+$", wt), wt, NA))

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
