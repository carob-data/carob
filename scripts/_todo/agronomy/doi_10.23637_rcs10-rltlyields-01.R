# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Rothamsted long-term liming experiment crop yields 1962-1996

The experiment tests the effects of different amounts of lime (and thus soil pH), P and K on the yields of a sequence of arable crops, on a silty clay loam soil at Rothamsted Experimental Farm, from 1962-1996. Mg, Mn and S were tested on split plots at different times. Target soil pH was 4.5, 5.5, 6.5 and 7.5. The dataset contains plot and sub-plot yields for all plots and years, 1962-1996, details of all treatments applied (lime, P, K, Mg, Mn and S), and agronomic details (crop variety, sowing and harvest date, basal fertilizer).
"

issues <- "
	Yields of 1962 are the same for plots with the same lime and P level; they are probably means and not plot yields.
	The amount of Mn applied in 1987 is not known (12 l/ha of manganese lignin polycarboxylate).
	P level P1 was 25 kg P/ha according to the yield books, but 50 kg P/ha in some field plans (8 plots).
	S in the magnesium sulfate of 1974-1978 is not reported; S_fertilizer of these plots is missing.
	The type of the N fertilizer, and of the basal K and Mg since 1981, is not reported.
"

notes <- "
	Four lime levels (target pH 4.5, 5.5, 6.5 and 7.5) by P and K levels. Plots were split to test Mg (1974-1980), Mn (1987-1990), and S (1991-1996).
	Rapeseed of 1976 was harvested as a green crop and has zeros in the source; these yields were set to missing.
	There is no yield for 1992 and 1994 because the crops failed.
	Fallow years are included, with crop 'none'.
	Potato yield is fresh weight; other yields are at 85 or 90% dry matter.
	In 1962, the plots with the highest lime level received 15 t/ha.
	The 1993 winter lupins were in the field for 368 days.
"

	uri <- "doi:10.23637/rcs10-rltlyields-01"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	# Rothamsted download does not include a Dataverse metadata json readable by get_metadata().
	meta <- data.frame(
		uri = uri,
		dataset_id = "doi_10.23637_rcs10-rltlyields-01",
		title = "Rothamsted long-term liming experiment crop yields 1962-1996.",
		authors = "Margaret Glendining; Jonathan Holland; Steve McGrath; Keith Goulding",
		authors_email = NA,
		date_published = "2021",
		publisher = "Electronic Rothamsted Archive, Rothamsted Research",
		version = "1.0",
		license = "CC-BY-4.0",
		description = "The experiment tests the effects of different amounts of lime (and thus soil pH), P and K on the yields of a sequence of arable crops, on a silty clay loam soil at Rothamsted Experimental Farm, from 1962-1996.",
		data_citation = "Margaret Glendining; Jonathan Holland; Steve McGrath; Keith Goulding (2021). Rothamsted long-term liming experiment crop yields 1962-1996. Electronic Rothamsted Archive, Rothamsted Research. Version 1.0. doi:10.23637/rcs10-rltlyields-01",
		carob_group = group,
		data_organization = "ROTH",
		publication = "doi:10.1016/j.eja.2019.02.016",
		project = "Rothamsted long-term experiments",
		design = "factorial, two blocks, split plots from 1974 to 1980 and from 1987 to 1996",
		data_type = "experiment",
		treatment_vars = "lime;P_fertilizer;K_fertilizer;Mg_fertilizer;Mn_fertilizer;S_fertilizer",
		response_vars = "yield",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon; Claude Opus 5.6",
		carob_completion = 95
	)

	f <- ff[basename(ff) == "crop_data.csv"]
	# * is not available. The other columns with - (no treatment) are factors
	r <- read.csv(f, na.strings=c("", "*", "NA"), strip.white=TRUE)
	names(r) <- trimws(gsub("\\.+$", "", names(r)))

	crops <- data.frame(
		name = c("spring beans", "spring barley", "potatoes", "fallow", "spring oats", "spring oilseed rape", "winter triticale",
			"spring lupins", "spring linseed", "winter oilseed rape", "winter lupins", "winter wheat"),
		crop = c("faba bean", "barley", "potato", "none", "oats", "rapeseed", "triticale",
			"white lupin", "flax", "rapeseed", "white lupin", "wheat"),
		part = c("seed", "grain", "tubers", "none", "grain", "seed", "grain", "seed", "seed", "seed", "seed", "grain")
	)
	i <- match(r$crop, crops$name)

	# treatments; - if there was no such treatment
	trt <- paste0("lime ", r$liming_factor_level, ", P ", r$p_factor_level)
	trt <- ifelse(r$k_factor_level == "-", trt, paste0(trt, ", K ", r$k_factor_level))
	trt <- ifelse(r$mg_factor_level == "-", trt, paste0(trt, ", Mg ", r$mg_factor_level))
	trt <- ifelse(r$mn_factor_level == "-", trt, paste0(trt, ", Mn ", r$mn_factor_level))
	trt <- ifelse(r$s_factor_level == "-", trt, paste0(trt, ", S ", r$s_factor_level))

	d <- data.frame(
		trial_id = paste0("liming_", r$harvest_year),
		LTE_name = "Rothamsted Long-Term Liming Experiment",
		country = "United Kingdom",
		adm1 = "England",
		location = r$site,
		latitude = 51.810,
		longitude = -0.376,
		geo_from_source = FALSE,
		geo_source = "LLM memory",
		geo_uncertainty = 1000,
		soil_texture = "silty clay loam",
		plot_id = ifelse(r$sub.plot == "-", r$plot, paste(r$plot, r$sub.plot, sep="-")),
		rep = r$block,
		treatment = trt,
		crop = crops$crop[i],
		variety = r$variety,
		planting_date = r$sow_date,
		harvest_date = r$harvest_date,
		# from t/ha
		yield = r$yield * 1000,
		yield_part = crops$part[i],
		yield_moisture = 100 - r$X._dry_matter,
		# from t/ha
		lime = r$annual_lime * 1000,
		lime_used = r$annual_lime > 0,
		lime_date = r$lime_date,
		N_fertilizer = r$n_basal_rate,
		P_fertilizer = r$p_rate_annual,
		on_farm = FALSE,
		is_survey = FALSE
	)

	# treatment and basal; the treatment is missing if there was none
	K <- ifelse(r$k_factor_level == "-", 0, r$k_rate_annual)
	Mg <- ifelse(r$mg_factor_level == "-", 0, r$mg_rate_annual)
	d$K_fertilizer <- K + r$k_basal_rate
	d$Mg_fertilizer <- Mg + r$mg_basal_rate
	d$Mn_fertilizer <- ifelse(r$mn_factor_level == "-", 0, r$mn_rate_annual)
	d$S_fertilizer <- ifelse(r$s_factor_level == "-", 0, r$s_rate_annual)
	# magnesium sulfate
	d$S_fertilizer[Mg > 0] <- NA
	d$fertilizer_used <- d$N_fertilizer > 0 | d$P_fertilizer > 0 | d$K_fertilizer > 0 | d$Mg_fertilizer > 0 | r$mn_factor_level == "Mn" | r$s_factor_level == "S"

	# harvested as a green crop
	d$yield[r$harvest_year == 1976] <- NA

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
