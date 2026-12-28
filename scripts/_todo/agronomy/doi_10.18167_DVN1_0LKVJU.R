# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# ratoon_number: crop cycle (0 = plant cane, 1 = first ratoon, ...)
# ratoon_date: start of the ratoon crop (harvest of the previous crop)
# herbicide_tfi: herbicide treatment frequency index of the crop cycle
# weed_cover_row, weed_cover_interrow: ground cover by weeds in the row and in the inter-row, %
# intercrop_cover, intercrop_cover_row, intercrop_cover_interrow: ground cover by the intercrop in the plot, in the row, and in the inter-row, %
# weed_species_cover: ground cover by one weed species, %

## NEW VALUES
# weeding_method: mowing, duckfoot


carob_script <- function(path) {

"
Experimental dataset for the evaluation of mechanical weed control methods with and without tillage (2018 - 2019) - P12 trial - Projet AgriecoH

The AgriecoH (Agro-equipment and low Herbicide innovation) project, an Ecophyto experimentation project with innovative micromechanisation techniques to reduce the use of herbicides in cane. This project is based on trials conducted in experimental stations or in co-design with growers in Réunion. This is an experimental dataset from an irrigated sugarcane trial (R1) set up in 2018 and harvested in 2019, at the La Mare experimental site.
"

issues <- "
	P2 and P5 (chemical weeding): herbicide frequency index is 5.6, but products and dates are not given.
	The product applied on 2019-04-03 (P1, P3, P4) is not given.
	P3: manual weeding on 2019-01-30, but the number of manual weedings is 0.
"

notes <- "
	One plot per treatment, except for the chemical reference (P2 and P5).
	The control (TE) was not harvested; it was weeded by hand and got extra N (41.4 kg/ha) on 2019-01-23.
	The cowpea sown between the rows of P3 is a separate record with the same plot_id; it was not harvested.
	P and K rates are P2O5 and K2O (N-P-K 120-80-192 and 82.5-44-121 kg/ha); converted to P and K.
	herbicide_product_dose is in ml/ha of the product, except for metribuzin (g/ha).
	The dose of 2500 ml/ha of s-metolachlor and of mesotrione on 2018-10-09 is one product with both.
	The first herbicides were applied on the row; glyphosate (P4) in the inter-row.
	Soil was sampled once for the trial, a year before the start of this crop.
	yield is fresh cane weight.

	NOT PROCESSED: Bordure, Chemins (weeds on borders and paths).
	NOT PROCESSED: ground cover \"Weeding\" (sum of weeds and cover crop); soil C/N and available water.
	duplicate_in: the yields of plots P2, P3 and P5 are also in the compilation doi:10.18167/DVN1/RR8FQX.
"

	uri <- "doi:10.18167/DVN1/0LKVJU"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=2,
		data_organization = "CIRAD; eRcane",
		publication = NA,
		project = "AgriecoH",
		related_to = "overlaps:doi_10.18167_DVN1_RR8FQX",
		design = "unreplicated strips; two plots of the reference treatment",
		data_type = "experiment",
		treatment_vars = "weeding_method;intercrops;herbicide_product;herbicide_tfi",
		response_vars = "yield;sugar_content;weed_cover;weed_species_cover;intercrop_cover",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 95
	)

	f1 <- ff[basename(ff) == "Accession.xlsx"]
	f2 <- ff[basename(ff) == "Experimental_design.xlsx"]
	f3 <- ff[basename(ff) == "ITK.xlsx"]
	f4 <- ff[basename(ff) == "Observation.xlsx"]
	f5 <- ff[basename(ff) == "Weather.xlsx"]

	r1 <- carobiner::read.excel(f1, sheet="Taxo")
	r2d <- carobiner::read.excel(f2, sheet="Design", col_types="text")
	r2u <- carobiner::read.excel(f2, sheet="Factor_Unit")
	r2t <- carobiner::read.excel(f2, sheet="Factor_Trial")
	r3 <- carobiner::read.excel(f3, sheet="Itk", col_types="text")
	r4 <- carobiner::read.excel(f4, sheet="PlotPlant_data", col_types="text")
	r5 <- carobiner::read.excel(f5, sheet="Weather_day")

	plots <- c("P1", "P2", "P3", "P4", "P5", "P6", "TE")

	## d1: treatments
	d1 <- merge(r2u[r2u$unit_code %in% plots, c("unit_code", "factor_level")], r2t[, c("factor_level", "description")], by="factor_level")
	d1 <- merge(d1, r2d[, c("unit_code", "surface")], by="unit_code")
	d1 <- data.frame(
		plot_id = d1$unit_code,
		plot_area = as.numeric(d1$surface),
		rep = ifelse(d1$unit_code == "P5", 2L, 1L),
		treatment = gsub(" +", " ", d1$description)
	)

	## d2: management. The values that are not in the data (P2 and P5) are NA
	itk <- data.frame(
		plot_id = gsub("_.*", "", r3$unit_code),
		date = as.character(as.Date(r3$itk_date, "%d/%m/%Y")),
		variable = r3$itk_variable,
		value = r3$itk_value
	)
	itk <- itk[itk$plot_id %in% plots, ]

	fert <- itk[grepl("^ferti_", itk$variable), ]
	fert$value <- as.numeric(fert$value)
	fert$variable <- substr(fert$variable, 7, 7)
	d2 <- reshape(aggregate(value ~ plot_id + variable, data=fert, FUN=sum), direction="wide", idvar="plot_id", timevar="variable")
	d2 <- data.frame(
		plot_id = d2$plot_id,
		N_fertilizer = d2$value.N,
		P_fertilizer = d2$value.P / 2.29,
		K_fertilizer = d2$value.K / 1.2051
	)
	fdate <- unique(fert[order(fert$date), c("plot_id", "date")])
	d2 <- merge(d2, aggregate(cbind(fertilizer_date=date) ~ plot_id, data=fdate, FUN=paste, collapse=";"), by="plot_id")
	d2$N_splits <- ifelse(d2$plot_id == "TE", 3L, 2L)

	products <- data.frame(
		variable = c("herbicide_merlin_L.ha-1", "herbicide_prowl_L.ha-1", "herbicide_camix_L.ha-1", "herbicide_roundup_L.ha-1", "herbicide_2.4D_L.ha-1", "herbicide_sencoral_kg.ha-1", "herbicide_callisto_L.ha-1", "herbicide_application"),
		herbicide_product = c("isoxaflutole", "pendimethalin", "s-metolachlor;mesotrione", "glyphosate", "2,4-D", "metribuzin", "mesotrione", "unknown")
	)
	herb <- merge(itk, products, by="variable")
	herb$value <- c("0.067"=67, "3"=3000, "2.5"="2500;2500", "5"=5000, "1"=1000, "0.625"=625, "0.75"=750)[herb$value]   # L or kg to ml or g
	herb <- herb[order(herb$plot_id, herb$date), ]
	hdate <- unique(herb[, c("plot_id", "date")])
	d3 <- aggregate(cbind(herbicide_product, herbicide_product_dose=value) ~ plot_id, data=herb, FUN=paste, collapse=";", na.action=na.pass)
	d3 <- merge(d3, aggregate(cbind(herbicide_dates=date) ~ plot_id, data=hdate, FUN=paste, collapse=";"), by="plot_id")
	d3 <- merge(d3, aggregate(cbind(herbicide_times=date) ~ plot_id, data=hdate, FUN=length), by="plot_id")
	d3$herbicide_times <- as.integer(d3$herbicide_times)

	weed <- itk[grepl("^Weeding_", itk$variable), ]
	weed <- weed[order(weed$date), ]
	d4 <- aggregate(cbind(weeding_dates=date) ~ plot_id, data=weed, FUN=paste, collapse=";")
	d4 <- merge(d4, data.frame(
		plot_id = plots,
		weeding_method = c("mowing", "none", "duckfoot;manual", "none", "none", "duckfoot", "manual"),
		weeding_times = c(1L, 0L, 2L, 0L, 0L, 1L, 1L)
	), by="plot_id", all=TRUE)
	d4$weeding_done <- d4$weeding_times > 0

	## d5: yield
	obs <- data.frame(
		plot_id = gsub("_.*", "", r4$UNIT_CODE),
		unit = sub("^[^_]+_?", "", r4$UNIT_CODE),
		date = as.character(as.Date(r4$OBS_DATE, "%d/%m/%Y")),
		variable = r4$OBS_VARIABLE,
		value = r4$VALEUR_QUANTITATIVE
	)
	y1 <- obs[obs$variable == "Yield_CAS_tha", ]
	y2 <- obs[obs$variable == "Richness_Sugar_CAS", ]
	y3 <- obs[obs$variable == "IFTH_tot_cycle", ]
	d5 <- merge(
		data.frame(plot_id=y1$plot_id, yield=as.numeric(y1$value) * 1000),
		data.frame(plot_id=y2$plot_id, sugar_content=as.numeric(y2$value)), by="plot_id")
	d5 <- merge(d5, data.frame(plot_id=y3$plot_id, herbicide_tfi=as.numeric(y3$value)), by="plot_id", all=TRUE)

	d <- merge(d1, d2, by="plot_id", all.x=TRUE)
	d <- merge(d, d3, by="plot_id", all.x=TRUE)
	d <- merge(d, d4, by="plot_id", all.x=TRUE)
	d <- merge(d, d5, by="plot_id", all.x=TRUE)

	d$fertilizer_used <- TRUE
	d$fertilizer_type <- "NPK"
	d$herbicide_used <- d$plot_id != "TE"
	d$herbicide_product[d$plot_id %in% c("P2", "P5")] <- "unknown"
	d$herbicide_product[d$plot_id == "TE"] <- "none"
	d$herbicide_times[d$plot_id == "TE"] <- 0L
	d$herbicide_tfi[d$plot_id == "TE"] <- 0
	d$intercrops <- ifelse(d$plot_id == "P3", "cowpea", "none")
	d$crop <- "sugarcane"
	d$variety <- "R587"
	d$ratoon_number <- 1L
	d$ratoon_date <- "2018-10-02"
	d$harvest_date <- "2019-09-18"
	d$yield_part <- "stems"
	d$yield_isfresh <- TRUE

	## the cowpea in P3
	cowpea <- d[d$plot_id == "P3", c("plot_id", "plot_area", "rep", "treatment", "herbicide_used", "herbicide_product", "herbicide_product_dose", "herbicide_dates", "herbicide_times", "herbicide_tfi", "weeding_method", "weeding_times", "weeding_dates", "weeding_done")]
	cowpea <- data.frame(cowpea,
		crop = "cowpea",
		variety = "black",
		intercrops = "sugarcane",
		planting_date = "2018-11-19",
		planting_method = "mechanized",
		seed_rate = 22,
		fertilizer_used = FALSE,       # fertilizer was applied on the sugarcane rows
		fertilizer_type = "none",
		N_fertilizer = 0,
		P_fertilizer = 0,
		K_fertilizer = 0,
		yield_part = "none"
	)
	d <- carobiner::bindr(d, cowpea)
	d$intercropped <- d$plot_id == "P3"
	d$intercrop_type <- ifelse(d$intercropped, "row", "none")

	d$record_id <- 1:nrow(d)
	d$trial_id <- "P12_2018_2019"
	d$country <- "Réunion"
	d$location <- "La Mare, Sainte-Marie"
	d$longitude <- 55.53255556
	d$latitude <- -20.9036528
	d$elevation <- 70
	d$geo_from_source <- TRUE
	d$irrigated <- TRUE
	d$on_farm <- FALSE
	d$is_survey <- FALSE

	s <- obs[obs$plot_id == "P12" & !is.na(obs$date), ]
	s <- as.list(setNames(s$value, s$variable))
	d$soil_type <- s$soil_type_WRB
	d$soil_sample_date <- "2017-09-18"
	d$depth_top <- 0
	d$depth_bottom <- 30
	d$soil_pH <- as.numeric(s$soil_pH)
	d$soil_N_total <- as.numeric(s$"soil_organic_N_g.kg-1") * 1000
	d$soil_SOC <- as.numeric(s$"soil_organic_C_g.kg-1") / 10
	d$soil_P <- as.numeric(s$"soil_P_mg.kg-1")
	d$soil_K_exch <- as.numeric(s$"soil_exchange_K_cmol.kg-1")
	d$soil_Ca_exch <- as.numeric(s$"soil_exchange_Ca_cmol.kg-1")
	d$soil_Mg_exch <- as.numeric(s$"soil_exchange_Mg_cmol.kg-1")
	d$soil_Na_exch <- as.numeric(s$"soil_exchange_Na_cmol.kg-1")
	d$soil_CEC <- as.numeric(s$"soil_CEC_dm_cmol.kg-1")

	## long table: ground cover
	cover <- obs[obs$variable == "plant_ground_cover_%" & obs$plot_id %in% plots & !grepl("Weeding$", obs$unit) & !is.na(obs$value), ]
	cover$value <- as.numeric(cover$value)

	total <- data.frame(
		unit = c("Weed", "R_Weed", "IR_Weed", "CC", "R_CC", "IR_CC"),
		name = c("weed_cover", "weed_cover_row", "weed_cover_interrow", "intercrop_cover", "intercrop_cover_row", "intercrop_cover_interrow")
	)
	long1 <- merge(cover, total, by="unit")
	long1 <- reshape(long1[, c("plot_id", "date", "name", "value")], direction="wide", idvar=c("plot_id", "date"), timevar="name")
	names(long1) <- gsub("^value\\.", "", names(long1))

	long2 <- merge(cover, r1[, c("taxo_code", "taxo_name")], by.x="unit", by.y="taxo_code")
	long2 <- data.frame(
		plot_id = long2$plot_id,
		date = long2$date,
		weed_species = long2$taxo_name,
		weed_species_cover = long2$value
	)
	long2$weed_species <- carobiner::replace_values(long2$weed_species, c(
		"Amaranthus sp" = "Amaranthus sp.", "Datura inoxia" = "Datura innoxia"
	))
	long <- carobiner::bindr(long1, long2)
	long <- merge(d[d$crop == "sugarcane", c("record_id", "trial_id", "plot_id")], long, by="plot_id")

	## weather, interpolated
	wth <- data.frame(
		station_name = r5$nom_station,
		country = "Réunion",
		location = "La Mare, Sainte-Marie",
		longitude = 55.53255556,
		latitude = -20.9036528,
		elevation = 70,
		geo_from_source = TRUE,
		date = as.character(as.Date(r5$date, "%d/%m/%Y")),
		prec = as.numeric(r5$rain_day_interpol),
		srad = as.numeric(r5$global_radiation_interpol) * 1000,  # MJ to kJ
		tmin = as.numeric(r5$air_temp_min_day_interpol),
		temp = as.numeric(r5$air_temp_mean_day_interpol),
		tmax = as.numeric(r5$air_temp_max_day_interpol),
		ETP = as.numeric(r5$etp_interpol)
	)

	# the mean of P2 and P5 (chemical) and the yield of P3 (cowpea) are the records of P12 in 2018 in RR8FQX
	d$duplicate_in <- ifelse(d$plot_id %in% c("P2", "P3", "P5") & d$crop == "sugarcane", "doi_10.18167_DVN1_RR8FQX", NA)

	carobiner::write_files(path, meta, d, long=long, wth=wth, issues=issues, notes=notes)
}
