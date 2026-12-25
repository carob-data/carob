# R script for "carob"
# license: GPL (>=3)

## NEW VALUES
# OM_type: "biofer" (Biofer 10-3-1 pelleted organic fertilizer)
# OM_type: "ekovax" (Ekoväx 8-3-5-3 pelleted organic fertilizer)
# weeding_implement: "finger weeder" (mechanical finger weeder)

carob_script <- function(path) {

"
Long term trial on winter wheat

This dataset is part of the database compiled as an outcome of Work Area 1 in project OrganicYieldsUP. Variable definitions can be found here:  https://doi.org/10.5281/zenodo.15276082

Data on winter wheat from a long term trial on cereal production for the period 2015-2024 (available for researchers on request). The dataset comprises yield information on 35 varieties, fertilisation operations in eight localities (not all present all years: Tjärby, Berg, Uppsala, Malmö, Tygelsjö, Älvestad, Borrby, Tomelilla).
"

issues <- "
	Yield moisture is given as 0% for all records, with yields up to 11.3 t/ha. Is this really dry weight?
	Tomelilla 2023 has two records for Hallfreda with the same id; yield and protein are paired by their order.
	Fertilizer at Tygelsjö 2018 is dated 2018-08-08, a week before harvest.
	Uppsala 2020 has a comment about increased fertilization, but no fertilization is recorded.
	Uppsala 2024: 40 t/ha 'solid' cow manure, but the comment says liquid; taken as fresh liquid manure.
	The location of Älvestad is uncertain (postal code 591 78, Motala).
"

notes <- "
	Organic variety trial with 25 site-years; most sites have no operations for some years.
	Where the sowing and harvest dates are not given, the year is used (sowing in the year before harvest).
	The harvest date 2015-08-21 is recorded for Berg 2016 but is for Berg 2015.
	The second fertilization at Berg 2021 is dated 2022-06-08; changed to 2021-06-08.
	N, P and K are from the product names (such as Biofer 10-3-1), that have elemental P and K in Sweden.
	N, P and K in manure and in the unknown product (Berg 2019) are not known.
	Variety names are harmonized; the breeder's codes are in variety_alt.
	NOT PROCESSED: the daily weather table, because it has no dates.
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
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 85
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

	# some variety names have a breeder's code in parentheses
	vname <- trimws(gsub("_", " ", r1$variety_name))
	valt <- ifelse(grepl("(", vname, fixed=TRUE), gsub(".*\\(|\\)", "", vname), NA)
	vname <- trimws(sub("\\(.*", "", vname))

	d1 <- data.frame(
		site_id = r1$fk_site_id,
		spatial_id = trimws(r1$pk_spatial_design_id),
		country = r1$country,
		location = trimws(r1$Town),
		crop = "wheat",
		variety_type = "winter",
		variety = vname,
		variety_alt = valt,
		treatment = vname,
		yield_part = "grain",
		yield = r1$yield_biomass * 1000,
		yield_moisture = r1$residue_moisture,
		trial_id = paste(trimws(r1$Town), r1$year, sep="_"),
		year = r1$year
	)

	p_idx <- which(r2$quality_indicator == "crude protein content (%)")
	d2 <- data.frame(
		spatial_id = trimws(r2$fk_spatial_design_id[p_idx]),
		grain_protein = as.numeric(r2$qi_value[p_idx])
	)
	# one id occurs twice
	d1$n <- ave(seq_along(d1$spatial_id), d1$spatial_id, FUN=seq_along)
	d2$n <- ave(seq_along(d2$spatial_id), d2$spatial_id, FUN=seq_along)

	# organic fertilizers with elemental N-P-K(-S) in their name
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
			ifelse(com == "Ekoväx 8-3-5-3", qty * 0.05,
			ifelse(com == "Vinass 4-0-4", qty * 0.04, NA_real_))),
		date = as.character(as.Date(r3$operation_date))
	)
	i <- which(f_app$site_id == "WHE_Berg_2021" & f_app$date == "2022-06-08")
	f_app$date[i] <- "2021-06-08"
	# cattle manure without a comment
	f_app$OM_type[r3$fertiliser_source == "cattle"] <- "liquid manure"
	sites <- unique(f_app$site_id)
	d3 <- data.frame(
		site_id = sites,
		OM_used = TRUE,
		OM_type = vapply(sites, function(s) paste(unique(na.omit(f_app$OM_type[f_app$site_id == s])), collapse=";"), ""),
		OM_amount = vapply(sites, function(s) sum(f_app$OM_amount[f_app$site_id == s], na.rm=TRUE), 0),
		N_organic = vapply(sites, function(s) { x <- f_app$N_organic[f_app$site_id == s]; if (all(is.na(x))) NA_real_ else sum(x, na.rm=TRUE) }, 0),
		P_organic = vapply(sites, function(s) { x <- f_app$P_organic[f_app$site_id == s]; if (all(is.na(x))) NA_real_ else sum(x, na.rm=TRUE) }, 0),
		K_organic = vapply(sites, function(s) { x <- f_app$K_organic[f_app$site_id == s]; if (all(is.na(x))) NA_real_ else sum(x, na.rm=TRUE) }, 0),
		fertilizer_date = vapply(sites, function(s) paste(sort(unique(na.omit(f_app$date[f_app$site_id == s]))), collapse=";"), "")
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
	d5$site_id[d5$site_id == "WHE_Berg_2016" & d5$harvest_date == "2015-08-21"] <- "WHE_Berg_2015"
	d5 <- d5[!is.na(d5$harvest_date) & !duplicated(d5$site_id), ]

	wsites <- unique(r6$fk_site_id)
	d6 <- data.frame(
		site_id = wsites,
		weeding_done = TRUE,
		weeding_times = vapply(wsites, function(s) sum(r6$fk_site_id == s), 0L),
		weeding_dates = vapply(wsites, function(s) paste(sort(as.character(as.Date(r6$operation_date[r6$fk_site_id == s]))), collapse=";"), ""),
		weeding_implement = vapply(wsites, function(s) paste(unique(gsub("_", " ", trimws(r6$machinery_used[r6$fk_site_id == s]))), collapse=";"), "")
	)

	geo <- data.frame(
		location = c("Tjärby", "Berg", "Uppsala", "Malmö", "Tygelsjö", "Älvestad", "Borrby", "Tomelilla"),
		adm1 = c("Halland", "Östergötland", "Uppsala", "Skåne", "Skåne", "Östergötland", "Skåne", "Skåne"),
		longitude = c(13.033, 15.530, 17.639, 13.000, 12.967, 15.267, 14.180, 13.955),
		latitude = c(56.533, 58.490, 59.858, 55.606, 55.517, 58.583, 55.457, 55.543),
		geo_uncertainty = c(5000, 10000, 8000, 8000, 3000, 20000, 2000, 3000),
		geo_source = c("https://en.wikipedia.org/wiki/Lilla_Tj%C3%A4rby", rep("LLM memory", 7))
	)

	d <- merge(d1, d2, by=c("spatial_id", "n"), all.x=TRUE)
	d <- merge(d, d3, by="site_id", all.x=TRUE)
	d <- merge(d, d4, by="site_id", all.x=TRUE)
	d <- merge(d, d5, by="site_id", all.x=TRUE)
	d <- merge(d, d6, by="site_id", all.x=TRUE)
	d <- merge(d, geo, by="location", all.x=TRUE)

	d$planting_date <- ifelse(is.na(d$planting_date), as.character(d$year - 1), d$planting_date)
	d$harvest_date <- ifelse(is.na(d$harvest_date), as.character(d$year), d$harvest_date)
	d$harvest_method <- "combine harvester"
	d$fertilizer_used <- FALSE
	d$N_fertilizer <- 0
	d$P_fertilizer <- 0
	d$K_fertilizer <- 0
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$geo_from_source <- FALSE
	d$site_id <- d$year <- d$n <- NULL
	d$spatial_id <- NULL

	carobiner::write_files(path, meta, d, issues = issues, notes = notes)
}
