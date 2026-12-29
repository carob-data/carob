# R script for "carob"
# license: GPL (>=3)

## NOTES
# YIELD equals TWTKG / NPH * 44.444 across all 32 plots (adjusted tuber yield in t/ha assuming 44,444 plants/ha = 0.75 x 0.30 m spacing); multiplied by 1000 for yield_adj (kg/ha).
# yield is calculated back to the observed yield with the number of plants harvested (NPH) and tubers planted (NTP): YIELD * NPH / NTP. It is the weight per plot / 9 m2 (40 plants at 44,444 plants/ha).
# Planting date ("PD: 22.3.16") is from 05_Map_Mel_4798.xlsx; variety_population is joined from 02_Data_catalogue_Mel_4798.xlsx.

## ISSUES
# No fertilizer, irrigation, harvest date, or yield moisture reported; Musanze coordinates from gazetteer (geo_from_source = FALSE).
# YIELD (yield_adj) is the tuber weight per harvested plant times 44,444 plants/ha, so it is high for clones with few surviving plants (CIP398193.511: 1 to 5 of 40 plants harvested).
# Planting date 22 March 2016 is in season B in Rwanda, but the description says season 2016A.

## NOT PROCESSED
# 01_Data_Mel_4798.xlsx: per-plot tuber counts (NT_I..III, NTT) and per-plot weights (NMT_I..III, TWTKG, TWTG, TWTH).
# 03_Summary_Mel_4798.xlsx (summary table), 04_Data_dictionary_Mel_4798.xlsx, 02_Data_catalogue_Mel_4798.xlsx resistance/processing notes.


carob_script <- function(path) {

"
Dataset for: 5 advanced clones introduced and bulked for evaluation in Rwanda

Evaluation of yield parameters of 6 clones introduced to Rwanda as processing varieties and planted in 2016A  season in Musanze station.
"

	uri <- "doi:10.21223/ECLZGG"
	group <- "varieties_potato"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = NA,
		design = "RCBD",
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield",
		notes = NA,
		carob_contributor = "Maryam Yahya",
		carob_date = "2026-12-19",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 90,
		carob_effort = 1
	)

	f <- ff[basename(ff) == "01_Data_Mel_4798.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))
	names(r) <- trimws(names(r))
	fcat <- ff[basename(ff) == "02_Data_catalogue_Mel_4798.xlsx"]
	rcat <- carobiner::read.excel(fcat, sheet="Catalogue description", na=c("", "NA"))
	names(rcat) <- trimws(names(rcat))
	norm_id <- function(x) gsub("\\s+", "", trimws(as.character(x)))
	# one plot has "CIP 392797.22" (with a space)
	variety <- gsub(" ", "", r$INSTN)
	pop_map <- setNames(trimws(as.character(rcat$Population)), norm_id(rcat[["Clone ID"]]))
	pop_map <- pop_map[!is.na(names(pop_map)) & nzchar(names(pop_map))]

	d <- data.frame(
		trial_id = "Musanze_2016A",
		country = "Rwanda",
		adm1 = "Northern Province",
		adm2 = "Musanze",
		location = "Musanze",
		latitude = -1.500,
		longitude = 29.633,
		planting_date = "2016-03-22",
		season = "first",
		crop = "potato",
		variety = variety,
		variety_code = ifelse(grepl("^CIP", variety), variety, NA_character_),
		variety_population = unname(pop_map[norm_id(variety)]),
		treatment = variety,
		rep = as.integer(r$REP),
		block_id = as.character(r$BLOCK),
		plot_id = as.character(r$PLOT),
		# observed yield, calculated back (see NOTES)
		yield = as.numeric(r$YIELD) * 1000 * r$NPH / r$NTP,
		yield_adj = as.numeric(r$YIELD) * 1000,
		seed_density = 44444,
		plants_lost = 100 * (1 - r$NPH / r$NTP),
		yield_part = "tubers",
		yield_isfresh = TRUE,
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = FALSE,
		geo_uncertainty = 5000,
		geo_source = "gazetteer"
	)
	
	carobiner::write_files(path, meta, d)
}
