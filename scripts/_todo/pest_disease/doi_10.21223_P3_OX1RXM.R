# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# trap_insecticide: insecticide regime on the faba bean trap-crop strip ("insecticide", "none", or NA when no trap crop)
# leaflet: sampled potato leaflet index within each plot (1-9)
# larvae_per_leaflet: Liriomyza huidobrensis larvae recovered per potato leaflet
# feeding_punctures: leafminer feeding punctures per potato leaflet
# adult_trap_count: leafminer adults on yellow sticky traps in potato plots (count/trap as recorded)

carob_script <- function(path) {

"
Dataset for: Use of faba bean as trap crop on potato crop protection

Habitat manipulation by trap crops establishes a management component which allows to decrease insect pressure in main crop reducing the requirement of chemical pesticides. In the central coast of Peru, leafminer is one of the major biotic constraints in the production of potato (Solanum tuberosum L.), representing the harmfulest pest. Because of there is no information on the use of trap crop on potato crop protection in our conditions, the following research is to assess the effectiveness of faba bean (Vicia faba L.) around potato crop to control leafminer Liriomyza huidobrensis under field conditions. The research was conducted using an experimental randomized block design with six treatments and three replications. The activity of the leafminer (adults/trap, feeding and oviposition stings) was higher in trap crop than potato plots, displaying bean crop is attractive to adults of that specie.
"

	issues <- "
	Dataverse accessToSources \"-76.4, -12.083333\" is a longitude typo; CIP/UNALM La Molina coords used with geo_from_source = FALSE.
	Adult yellow sticky trap counts (tramp1-tramp10) are exact multiples of 16/3 (likely scaled); kept as recorded in adult_trap_count.
	Full methods (variety, insecticide a.i., fertilizer, irrigation, yield) are in Caytuiro 2015 thesis (hdl:20.500.12996/1414), not in raw files.
	"

	notes <- "
	Missing: yield, yield_moisture, yield_part, harvest_date, irrigated, N_fertilizer, P_fertilizer, K_fertilizer
	Field experiment at La Molina, Lima, Peru: faba bean trap-crop strips vs Liriomyza huidobrensis on potato (RCBD, 6 treatments x 3 reps).
	Evaluation dates and DAP recovered from summary block below row 162 of Larval Infestation sheet (planting 2009-07-08).
	Weekly larvae and feeding punctures (9 leaflets x 12 weeks) and sticky-trap adults (weeks 1-10) stored in long.
	Not processed: Variables sheet (definitions).
	Not processed: Summary blocks below row 162 on Larval Infestation (per-plot sums and treatment means; dates/DAP extracted from rows 165 and 194).
	"

	uri <- "doi:10.21223/P3/OX1RXM"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=5,
		data_organization = "CIP",
		publication = "hdl:20.500.12996/1414",
		project = "Expanding the rational and biological control of invasive Liriomyza leafminer flies to major horticultural production systems of East Africa",
		design = "randomized complete block design",
		data_type = "experiment",
		treatment_vars = "insecticide_used;intercropped;trap_insecticide",
		response_vars = "larvae_per_leaflet;feeding_punctures;adult_trap_count",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 85,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "Student thesis data 4 data.xlsx"]
	r1_raw <- carobiner::read.excel(f1, sheet="Larval Infestation data", col_types="text")
	r2 <- carobiner::read.excel(f1, sheet="Feeding data")
	r3 <- carobiner::read.excel(f1, sheet="Adult traps")

	# Weekly evaluation dates from row 165 (Excel serials); planting_date = first date - 19 DAP
	eval_dates <- as.Date(as.numeric(unlist(r1_raw[165, paste0("Infest_", 1:12)])), origin="1899-12-30")
	planting_date <- eval_dates[1] - 19L
	eval_dap <- as.integer(eval_dates - planting_date)
	eval_dates_chr <- as.character(eval_dates)

	leg <- data.frame(
		treatment = c("papa(+)_haba(+)", "papa(+)_haba(-)", "papa(+)", "papa(-)_haba(+)", "papa(-)_haba(-)", "papa(-)"),
		insecticide_used = c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE),
		intercropped = c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE),
		intercrops = c("faba bean", "faba bean", NA_character_, "faba bean", "faba bean", NA_character_),
		intercrop_type = c("strip", "strip", NA_character_, "strip", "strip", NA_character_),
		trap_insecticide = c("insecticide", "none", "no trap crop", "insecticide", "none", "no trap crop")
	)

	r1 <- r1_raw[trimws(r1_raw[["Treatment Name"]]) %in% leg$treatment, ]
	r2 <- r2[trimws(as.character(r2[["Treatment Name"]])) %in% leg$treatment, ]
	r3 <- r3[trimws(as.character(r3[["Treatment Name"]])) %in% leg$treatment, ]

	idx <- rep(seq_len(nrow(leg)), times=3)
	d <- data.frame(
		record_id = seq_len(nrow(leg) * 3),
		trial_id = "LaMolina_2009",
		country = "Peru",
		adm1 = "Lima",
		adm2 = "Lima",
		adm3 = "La Molina",
		location = "La Molina",
		latitude = -12.076289,
		longitude = -76.948417,
		geo_from_source = FALSE,
		geo_uncertainty = 2000,
		geo_source = "CIP/UNALM La Molina",
		planting_date = as.character(planting_date),
		crop = "potato",
		treatment = leg$treatment[idx],
		insecticide_used = leg$insecticide_used[idx],
		intercropped = leg$intercropped[idx],
		intercrops = leg$intercrops[idx],
		intercrop_type = leg$intercrop_type[idx],
		trap_insecticide = leg$trap_insecticide[idx],
		rep = rep(1:3, each=nrow(leg)),
		pest_species = "Liriomyza huidobrensis",
		stress = "pests",
		on_farm = FALSE,
		is_survey = FALSE
	)

	rid <- function(treatment, rep) {
		i <- match(paste(trimws(as.character(treatment)), as.integer(rep)), paste(d$treatment, d$rep))
		d$record_id[i]
	}

	week_block <- function(treatment, rep, leaflet, mat, prefix) {
		do.call(rbind, lapply(1:12, function(w) {
			data.frame(
				record_id = rid(treatment, rep),
				date = eval_dates_chr[w],
				DAP = eval_dap[w],
				order = as.integer(w),
				leaflet = as.integer(leaflet),
				value = as.integer(as.numeric(mat[[paste0(prefix, w)]]))
			)
		}))
	}

	lv <- week_block(r1[["Treatment Name"]], r1$Repetition, r1$Leaflet, r1, "Infest_")
	fv <- week_block(r2[["Treatment Name"]], r2$Repetition, r2$Leaflet, r2, "FeedPunct_")
	leaf <- merge(
		data.frame(record_id=lv$record_id, date=lv$date, DAP=lv$DAP, order=lv$order, leaflet=lv$leaflet, larvae_per_leaflet=lv$value),
		data.frame(record_id=fv$record_id, date=fv$date, DAP=fv$DAP, order=fv$order, leaflet=fv$leaflet, feeding_punctures=fv$value),
		by = c("record_id", "date", "DAP", "order", "leaflet"),
		all = TRUE
	)
	leaf$adult_trap_count <- NA_real_

	trap <- do.call(rbind, lapply(1:10, function(w) {
		data.frame(
			record_id = rid(r3[["Treatment Name"]], r3$Repetition),
			date = eval_dates_chr[w],
			DAP = eval_dap[w],
			order = as.integer(w),
			leaflet = NA_integer_,
			larvae_per_leaflet = NA_integer_,
			feeding_punctures = NA_integer_,
			adult_trap_count = as.numeric(r3[[paste0("tramp", w)]])
		)
	}))
	dlong <- rbind(leaf, trap)
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
