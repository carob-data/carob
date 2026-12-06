# R script for "carob"
# license: GPL (>=3)

## NOTES
# YIELD equals TWTKG / NPH * 44.444 across all 32 plots (adjusted tuber yield in t/ha assuming 44,444 plants/ha = 0.75 x 0.30 m spacing); multiplied by 1000 for yield (kg/ha).
# Planting date ("PD: 22.3.16") is from 05_Map_Mel_4798.xlsx; variety_population is joined from 02_Data_catalogue_Mel_4798.xlsx.
# Size classes I, II, III are <30, 30-60, >60 mm (written cm in dictionary).

## ISSUES
# No fertilizer, irrigation, harvest date, or yield moisture reported; Musanze coordinates from gazetteer (geo_from_source = FALSE).

## NEW VARIABLES
# tuber_n_class1_, tuber_n_class2_, tuber_n_class3_: tuber count per plot in size classes I (<30 mm), II (30-60 mm), and III (>60 mm).
# tuber_wt_class1_, tuber_wt_class2_, tuber_wt_class3_: tuber weight per plot (g) in size classes I, II, and III.
# tuber_n_total_: total tuber count per plot (NTT).
# tuber_weight_: total tuber weight per plot (kg, TWTKG).

## NOT PROCESSED
# 03_Summary_Mel_4798.xlsx (summary table), 04_Data_dictionary_Mel_4798.xlsx, 02_Data_catalogue_Mel_4798.xlsx resistance/processing notes.
# TWTG and TWTH (same weight as TWTKG in g and t); NTP and NPH (counts without stated plot area).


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
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield",
		notes = NA,
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 55,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "01_Data_Mel_4798.xlsx"]
	r <- carobiner::read.excel(f, na=c("", "NA"))
	names(r) <- trimws(names(r))
	fcat <- ff[basename(ff) == "02_Data_catalogue_Mel_4798.xlsx"]
	rcat <- carobiner::read.excel(fcat, sheet="Catalogue description", na=c("", "NA"))
	names(rcat) <- trimws(names(rcat))
	norm_id <- function(x) gsub("\\s+", "", trimws(as.character(x)))
	variety <- trimws(as.character(r$INSTN))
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
		tuber_n_class1_ = as.numeric(r$NT_I),
		tuber_wt_class1_ = as.numeric(r$NMT_I),
		tuber_n_class2_ = as.numeric(r$NT_II),
		tuber_wt_class2_ = as.numeric(r$NMT_II),
		tuber_n_class3_ = as.numeric(r$NT_III),
		tuber_wt_class3_ = as.numeric(r$NMT_III),
		tuber_n_total_ = as.numeric(r$NTT),
		tuber_weight_ = as.numeric(r$TWTKG),
		yield = as.numeric(r$YIELD) * 1000,
		yield_part = "tubers",
		yield_isfresh = TRUE,
		on_farm = FALSE,
		is_survey = FALSE,
		geo_from_source = FALSE
	)
	d <- d[!is.na(d$variety) & nzchar(d$variety), ]

	carobiner::write_files(path, meta, d)
}
