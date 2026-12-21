# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"CIMMYT’s durum wheat breeding program performed parallel selection in conventional tilled (CT) and zero tillage (ZT) soils with the aim to compare the effect of selection under either CT or ZT on the performance of selected progenies. From 16 initial crosses, 234 lines were selected under CT and 250 under ZT. All 484 lines were subsequently tested for yield and growth traits during three seasons (winter 2012-2013, 2013-2014 and 2014-2015) near Ciudad Obregon, Sonora, Mexico in three different testing environments. Those included ZT and CT with full irrigation and CT with reduced irrigation. The experiment was set-up as an alpha lattice design with three replications for each testing environment. Within each replication, genotypes were arranged randomly in three blocks of 160 and 170 genotypes. The dataset includes the following data: days to heading (DH), plant height (PHT), grain yield (GY) and two NDVI values (NDVI1 and NDVI2). Throughout the experiment, NDVI readings were recorded at regular intervals and growth curves were created based on the obtained data. For analysis, two values were selected, one measurement during early vegetative growth (NDVI1), around four weeks after planting, and the second at maximum growth (NDVI2)."

issues <- "
	Three plots in 2015 CT rep 3 have heading_days of 6-8 (likely missing tens digit); kept as reported.
"

notes <- "
	Legend states Year is harvest year for winter 2012-2013 to 2014-2015 seasons; set harvest_date = Year and planting_date = Year - 1.
	Early-vegetative (NDVI1) and maximum-growth (NDVI2) NDVI measurements are stored in long with growth_stage.
	Cross and selection stream (CT or ZT) are recorded in variety_traits.
	MISSING: N_fertilizer, P_fertilizer, K_fertilizer, and yield_moisture are not reported.
"

	uri <- "hdl:11529/10548473"
	group <- "agronomy"

	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		project = NA,
		# data_citation="Verhulst, Nele; Ammar, Karim; Honsdorf, Nora; Govaerts, Bram; Crossa, Jose; Vargas, Mateo, 2020. Parallel selection of durum wheat in conventional and zero tillage. https://hdl.handle.net/11529/10548473, CIMMYT Research Data & Software Repository Network, V1, UNF:6:C+bZEedQtaH9ce54/PaaNA== [fileUNF]",
		publication = NA,
		data_organization = "CIMMYT",
		design = "alpha lattice",
		data_type = "experiment",
		carob_contributor = "Fredy Chimire",
		carob_effort = NA,
		carob_date = "2024-03-24",
		treatment_vars = "land_prep_method;irrigation_fulfillment",
		response_vars = "yield;plant_height;heading_days;NDVI"
	)

	f <- ff[basename(ff) == "Database_902-Selection-Honsdorf_et_al.xlsx"]
	r <- carobiner::read.excel(f, sheet = "Data")

	sel <- r[["Selection stream"]]
	d <- data.frame(
		record_id = seq_len(nrow(r)),
		crop = "durum wheat",
		yield_part = "grain",
		yield = r$YLD * 1000,
		variety = as.character(r$Genotype),
		variety_traits = ifelse(sel == ".",
			paste0("cross=", r$Cross),
			paste0("cross=", r$Cross, "; selection_stream=", sel)),
		treatment = r$TEnv,
		trial_id = paste0("CENEB_", r$Year),
		plot_id = as.character(r$Plot),
		planting_date = as.character(r$Year - 1L),
		harvest_date = as.character(r$Year),
		rep = as.integer(r$Rep),
		heading_days = as.numeric(r$DH),
		plant_height = as.numeric(r$PHT),
		irrigated = TRUE,
		country = "Mexico",
		adm1 = "Sonora",
		location = "Ciudad Obregon",
		site = "CIMMYT CENEB",
		latitude = 27.3716,
		longitude = -109.9315,
		geo_from_source = FALSE,
		on_farm = FALSE,
		is_survey = FALSE
	)

	d$land_prep_method <- ifelse(d$treatment == "ZT", "none", "conventional")
	d$irrigation_fulfillment <- ifelse(d$treatment == "RI", "reduced", "full")

	d$treatment[d$treatment == "CT"] <- "conventional tillage"
	d$treatment[d$treatment == "ZT"] <- "zero tillage"
	d$treatment[d$treatment == "RI"] <- "reduced irrigation with conventional tillage"

	dlong <- rbind(
		data.frame(record_id = d$record_id, order = 1L, growth_stage = "early vegetative", NDVI = as.numeric(r$NDVI1)),
		data.frame(record_id = d$record_id, order = 2L, growth_stage = "maximum growth", NDVI = as.numeric(r$NDVI2))
	)
	dlong <- dlong[!is.na(dlong$NDVI), ]

	carobiner::write_files(meta, d, path=path, long=dlong, issues=issues, notes=notes)
}
