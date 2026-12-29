# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"In the Agoro improved irrigation scheme, the existing practice is that paddy rice fields are alternated with fallow period of about 5 months before planting is resumed. During the fallow periods, there is prolific re-growth of mixed weeds, grasses and shrubs which become part of local grazing pastures during the dry season. However, this re-grown vegetation also significantly increases the work required to prepare the land again for rice the next season. A rotation of rice-sweetpotato-rice might ease field management for both crops, reduce the costs of rice production as well as provide early planting material for sweetpotato upland growing. A study was initiated in Agoro rice scheme during the 1st season of 2016 to determine the effect of sweetpotato-rice seed crop rotation on rice seed purity, sweetpotato pest and disease prevalence, sweetpotato root and vine yield, and the cost-benefit ratio of different rotation options for providing basic seed in a timely manner to sweetpotato vine multipliers. Treatments included crop rotations of sweetpotato-rice–sweetpotato; rice-sweetpotato-rice; rice-rice-rice and sweetpotato-sweetpotato-sweetpotato. The study was set up using Randomised Complete Block Design (RCBD) with four replicates with sweetpotato varieties NASPOT 11 (Cream fleshed), NASPOT 10 and Ejumula (both orange fleshed) and rice varieties New WITA 9, Okile and Komboka. Data were collected on incidence and severity of SPVD and Alternaria blight, weevil infestation, plant vigour, root and vine weight (for sweetpotato), plant height, number of productive tillers, flowering, grain yield and rice biomass dry weight at harvest (for rice). (2016)"

issues <- "
	The plot file only codes Control and Rotation, so the exact rice-sweetpotato rotation sequences cannot be assigned to crop_rotation.
	Yields in the source are weight per harvested plant x 33,333 plants/ha. The size of the plots and the number of plants planted are not reported, so the observed yield is not known.
	Source root and vine yields are scaled by harvested plant count (NOPH * 0.3 m2) rather than fixed plot area, producing extreme values when NOPH is low (row 58: 111.9 t/ha vines with NOPH = 7) or root weights are anomalously high (row 66: 147.0 t/ha from TRW = 198.5 kg; row 71: 105.8 t/ha); kept as reported.
"

notes <- "
	The total root yield in the source is in yield_adj; yield is missing.
	Not processed: vine yield (Wt Vines) and commercial root yield (RCTHA), because these are also adjusted for the number of plants.
	Only sweetpotato data are included in the repository; rice data are not available.
	Georeferenced Agoro Irrigation Scheme (Lamwo District, Uganda) from GeoNames (geo_from_source = FALSE).
	Missing: harvest_date, yield_moisture, and fertilizer rates (not reported in source file).
	Not processed: STSPWV (striped sweetpotato weevil 1-9 score) and per-plot counts/weights (NOPH, NOCR, NONC, TNRPLOT, CRW, NCRW, TRW, VW).
"

	uri <- "doi:10.21223/P3/RBR0FG"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=1,
		data_organization = "CIP;NARO",
		publication = "http://www.sweetpotatoknowledge.org/wp-content/uploads/2017/10/SA10-Rice-sp-Rice-rotation-agronomic-benefits-and-profitability-analysis.pdf",
		project = NA,
		data_type = "experiment",
		response_vars = "yield_adj",
		treatment_vars = "variety;treatment",
		carob_contributor = "Cedric Ngakou",
		carob_effort = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "2024-10-02",
		design = "RCBD"
	)

	f <- ff[basename(ff) == "Final data_Sweetpotato-Rice Rotation.xls"]
	r <- carobiner::read.excel(f)

	d <- data.frame(
		country = "Uganda",
		adm1 = "Lamwo",
		location = "Agoro",
		latitude = 3.7658,
		longitude = 33.0011,
		geo_from_source = FALSE,
		trial_id = r$Season,
		season = ifelse(grepl("A$", r$Season), "first", "second"),
		planting_date = gsub("A|B", "", r$Season),
		variety = r$Variety,
		treatment = r$Treatment,
		rep = as.integer(r$Replication),
		# weight per harvested plant x 33,333 plants/ha, see issues
		yield = as.numeric(NA),
		yield_adj = r$`T-Roots-H/ha` * 1000,
		disease = "alternaria blight",
		disease_severity = as.character(r$`ALT1, AS1`),
		virus_severity = as.character(r$SPVD),
		severity_scale = "1-9",
		crop = "sweetpotato",
		yield_part = "roots",
		yield_isfresh = TRUE,
		on_farm = TRUE,
		irrigated = TRUE,
		is_survey = FALSE,
		inoculated = FALSE
	)

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
