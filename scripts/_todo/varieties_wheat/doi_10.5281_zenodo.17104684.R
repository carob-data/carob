# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# OM_type: "biofer" (Biofer 10-3-1 pelleted organic fertilizer)
# OM_type: "ekovax" (Ekoväx 8-3-5-3 pelleted organic fertilizer)
# OM_type: "vinasse" (Vinass 4-0-4 liquid beet vinasse fertilizer)
# weeding_implement: "finger weeder" (mechanical finger weeder)

carob_script <- function(path) {

"
Long term trial on winter wheat

This dataset is part of the database compiled as an outcome of Work Area 1 in project OrganicYieldsUP. Variable definitions can be found here:  https://doi.org/10.5281/zenodo.15276082

Data on winter wheat from a long term trial on cereal production for the period 2015-2024 (available for researchers on request). The dataset comprises yield information on 35 varieties, fertilisation operations in eight localities (not all present all years: Tjärby, Berg, Uppsala, Malmö, Tygelsjö, Älvestad, Borrby, Tomelilla).
"

	issues <- "
	Requires DBI and RSQLite to read the SQLite archive.
	Vinass 4-0-4 potassium grade (4% K vs K2O) is unconfirmed on WHE_Älvestad_2020; K_organic left NA on that site-year.
	All 23,377 rows in weather_data_daily_tbl have weather_date = NA (plus corrupt temp/wind values up to 60 C and 75 m/s), so wth is omitted.
	"

	notes <- "
	SLU OrganicYieldsUP winter wheat organic variety trials in Sweden (2015-2024; 35 varieties across 8 localities).
	Yield is from harvest_variety_view (t/ha -> kg/ha); residue_moisture is 0% (dry weight) on all 182 rows; grain protein (%) is from harvest_quality_ind_tbl.
	Trials are under organic management (fertilizer_used = FALSE, N/P/K_fertilizer = 0); organic fertilizers are aggregated per site-year in OM_amount (kg/ha), OM_type, and N_organic/P_organic/K_organic.
	Swedish organic pelleted fertilizers declare elemental NPK: Biofer 10-3-1 = 10% N, 3% P, 1% K; Ekoväx 8-3-5-3 = 8% N, 3% P, 5% K (+ 3% S); Vinass 4-0-4 = 4% N, 0% P.
	Planting dates/implement (\"seed drill\"), harvest dates, and mechanical weeding operations (\"finger weeder\") are merged per site-year; town coordinates and Swedish counties (adm1) are imputed from town names (geo_from_source = FALSE).
	Missing: irrigated: irrigation management is not recorded in the SQLite tables.
	Not processed: weather_data_daily_tbl: all 23,377 rows lack weather_date (NA) and contain corrupt extreme values.
	Not processed: harvest_implement (\"combine_harvester\"): no corresponding variable in terminag.
	"

	uri <- "doi:10.5281/zenodo.17104684"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=8, minor=NA,
		data_organization = "SLU",
		publication = NA,
		project = "OrganicYieldsUP",
		design = NA,
		data_type = "experiment",
		treatment_vars = "variety",
		response_vars = "yield;grain_protein",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 85,
		carob_effort = 0
	)

	f <- ff[basename(ff) == "SLU_variety_trial_Winter_wheat_WHE_zenodo_2025_09_18.sqlite"]

	con <- DBI::dbConnect(RSQLite::SQLite(), f)
	r1 <- DBI::dbReadTable(con, "harvest_variety_view")
	r2 <- DBI::dbReadTable(con, "harvest_quality_ind_tbl")
	r3 <- DBI::dbReadTable(con, "farm_op_fertilisation_view")
	r4 <- DBI::dbReadTable(con, "farm_operation_seedingplanting_tbl")
	r5 <- DBI::dbReadTable(con, "farm_operation_harvest_tbl")
	r6 <- DBI::dbReadTable(con, "farm_operation_weed_management_tbl")
	DBI::dbDisconnect(con)

	d1 <- data.frame(
		site_id = r1$fk_site_id,
		spatial_id = r1$pk_spatial_design_id,
		country = r1$country,
		location = trimws(r1$Town),
		crop = "wheat",
		variety_type = "winter",
		variety = trimws(r1$variety_name),
		treatment = trimws(r1$variety_name),
		yield_part = "grain",
		yield = r1$yield_biomass * 1000,
		yield_moisture = r1$residue_moisture,
		trial_id = paste(trimws(r1$Town), r1$year, sep="_")
	)

	p_idx <- which(r2$quality_indicator == "crude protein content (%)")
	d2 <- data.frame(
		spatial_id = r2$fk_spatial_design_id[p_idx],
		grain_protein = as.numeric(r2$qi_value[p_idx])
	)

	# Swedish organic fertilizers (elemental NPK): Biofer 10-3-1, Ekoväx 8-3-5-3; Vinass 4-0-4 (K oxide vs elemental unconfirmed)
	com <- trimws(as.character(r3$comment_operation))
	com[is.na(com) | !nzchar(com)] <- "Organic fertilizer - unknown"
	om_map <- c(
		"Biofer 10-3-1" = "biofer",
		"Ekoväx 8-3-5-3" = "ekovax",
		"Vinass 4-0-4" = "vinasse",
		"Liqiud cow manure" = "liquid manure",
		"Organic fertilizer - unknown" = "unknown"
	)
	qty <- as.numeric(r3$fertiliser_quantity) * 1000
	f_app <- data.frame(
		site_id = r3$fk_site_id,
		OM_type = unname(om_map[com]),
		OM_amount = qty,
		N_organic = ifelse(com == "Biofer 10-3-1", qty * 0.10,
			ifelse(com == "Ekoväx 8-3-5-3", qty * 0.08,
			ifelse(com == "Vinass 4-0-4", qty * 0.04, NA_real_))),
		P_organic = ifelse(com == "Biofer 10-3-1", qty * 0.03,
			ifelse(com == "Ekoväx 8-3-5-3", qty * 0.03,
			ifelse(com == "Vinass 4-0-4", 0, NA_real_))),
		K_organic = ifelse(com == "Biofer 10-3-1", qty * 0.01,
			ifelse(com == "Ekoväx 8-3-5-3", qty * 0.05, NA_real_)),
		fertilizer_date = as.character(as.Date(r3$operation_date))
	)
	sites <- unique(f_app$site_id)
	d3 <- data.frame(
		site_id = sites,
		OM_used = TRUE,
		OM_type = vapply(sites, function(s) paste(unique(na.omit(f_app$OM_type[f_app$site_id == s])), collapse="; "), ""),
		OM_amount = vapply(sites, function(s) sum(f_app$OM_amount[f_app$site_id == s], na.rm=TRUE), 0),
		N_organic = vapply(sites, function(s) { x <- f_app$N_organic[f_app$site_id == s]; if (all(is.na(x))) NA_real_ else sum(x, na.rm=TRUE) }, 0),
		P_organic = vapply(sites, function(s) { x <- f_app$P_organic[f_app$site_id == s]; if (all(is.na(x))) NA_real_ else sum(x, na.rm=TRUE) }, 0),
		K_organic = vapply(sites, function(s) { x <- f_app$K_organic[f_app$site_id == s]; if (all(is.na(x))) NA_real_ else sum(x, na.rm=TRUE) }, 0),
		fertilizer_date = vapply(sites, function(s) paste(sort(unique(na.omit(f_app$fertilizer_date[f_app$site_id == s]))), collapse="; "), "")
	)

	d4 <- data.frame(
		site_id = r4$fk_site_id,
		planting_date = as.character(as.Date(r4$operation_date)),
		planting_implement = gsub("_", " ", trimws(r4$machinery_used))
	)
	d4 <- d4[!is.na(d4$planting_date) & !duplicated(d4$site_id), ]

	d5 <- data.frame(
		site_id = r5$fk_site_id,
		harvest_date = as.character(as.Date(r5$operation_date))
	)
	d5 <- d5[!is.na(d5$harvest_date) & !duplicated(d5$site_id), ]

	wsites <- unique(r6$fk_site_id)
	d6 <- data.frame(
		site_id = wsites,
		weeding_done = TRUE,
		weeding_times = vapply(wsites, function(s) sum(r6$fk_site_id == s), 0L),
		weeding_dates = vapply(wsites, function(s) paste(sort(as.character(as.Date(r6$operation_date[r6$fk_site_id == s]))), collapse="; "), ""),
		weeding_implement = vapply(wsites, function(s) paste(unique(gsub("_", " ", trimws(r6$machinery_used[r6$fk_site_id == s]))), collapse="; "), "")
	)

	geo <- data.frame(
		location = c("Tjärby", "Berg", "Uppsala", "Malmö", "Tygelsjö", "Älvestad", "Borrby", "Tomelilla"),
		adm1 = c("Halland", "Östergötland", "Uppsala", "Skåne", "Skåne", "Östergötland", "Skåne", "Skåne"),
		longitude = c(12.930, 15.900, 17.639, 13.000, 12.967, 15.267, 14.180, 13.955),
		latitude = c(56.633, 58.317, 59.858, 55.606, 55.517, 58.583, 55.457, 55.543),
		geo_uncertainty = c(5000, 25000, 8000, 8000, 3000, 5000, 2000, 3000),
		geo_source = "estimated from town name"
	)

	d <- merge(d1, d2, by="spatial_id", all.x=TRUE)
	d <- merge(d, d3, by="site_id", all.x=TRUE)
	d <- merge(d, d4, by="site_id", all.x=TRUE)
	d <- merge(d, d5, by="site_id", all.x=TRUE)
	d <- merge(d, d6, by="site_id", all.x=TRUE)
	d <- merge(d, geo, by="location", all.x=TRUE)

	d$fertilizer_used <- FALSE
	d$N_fertilizer <- 0
	d$P_fertilizer <- 0
	d$K_fertilizer <- 0
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE
	d$site_id <- NULL
	d$spatial_id <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
