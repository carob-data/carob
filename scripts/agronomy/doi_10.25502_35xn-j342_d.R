# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Cassava storage root yield as affected by planting stake orientation, diameter, fertilizer application and variety in three sites in SW Nigeria

The aim of this investment is to verify best planting practices for cassava and achieve impact at smallholder level at scale through agronomic decision support and tailored advice on simple low cost measures. Research results will be integrated with the AKILIMO service for smallholder cassava growers, so that these benefit the wider research-and-development community involved in agronomy-at-scale.
"

notes <- "
	Experiment 1 of three in Hauser et al. 2025 (doi:10.29328/journal.jpsp.1001148); coordinates, dates, rainfed status, and NPK rates (75-20-90 kg/ha elemental) confirmed from Methods.
	stake_diameter classes mapped to midpoints: small (15-24 mm) = 20 mm, large (25-40 mm) = 33 mm.
	yield is gross fresh root yield (FRYield + BRYield), yield_marketable is useful fresh root yield (FRYield), and dmy_storage is recomputed as FRYield * ppt_DM_roots because DRY_root_yield_Mg_ha tracks dry-matter proportion.
	Ile_Ife ID 165 had fresh/dry sub-sample masses transposed (ppt_DM_roots = 3.83); inverted to 1/3.83.
	Time series of plant_density, plant_height, and stem_density (NSP * plt_ha) are stored in the long table.
	NOT PROCESSED: NSP1-NSP4 (no plant density measured at weeks 1-4), no_bad_roots_plot, raw plot/subsample weights.
"

	uri <- "doi:10.25502/35xn-j342/d"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=NA, minor=NA,
		data_organization = "IITA",
		publication = "10.29328/journal.jpsp.1001148",
		project = "ACAI",
		design = "RCBD (2x2x3x2 factorial)",
		data_type = "on-station experiment",
		treatment_vars = "variety;stake_diameter;stake_orientation;N_fertilizer;P_fertilizer;K_fertilizer",
		response_vars = "yield;yield_marketable;dmy_storage;plant_density;storage_density",
		carob_contributor = "Robert Hijmans",
		carob_date = "2026-07-23",
		carob_completion = 80,
		carob_effort = .1
	)

	f2 <- ff[basename(ff) == "staggered-planting-stake-orientation-expt-1.csv"]
	r2 <- read.csv(f2, na.strings="nd")
	## drop blank/trailing rows
	r2 <- r2[!is.na(r2$ID) & r2$ID != "" & !is.na(r2$Site) & r2$Site != "", ]

	## fertilized plots received 75-20-90 kg/ha N-P-K (elemental; Methods, all
	## via NPK 15-15-15 + urea + KCl); control ("Nil") received nothing.
	fert <- tolower(trimws(r2$FERT)) != "nil"

	## root dry-matter proportion; one Ile_Ife record (ID 165) has the fresh/dry
	## sub-sample masses transposed (ppt > 1), corrected here as 1/x.
	dm_prop <- as.numeric(r2$ppt_DM_roots)
	dm_prop[!is.na(dm_prop) & dm_prop > 1] <- 1 / dm_prop[!is.na(dm_prop) & dm_prop > 1]

	d <- data.frame(
		trial_id = r2$Site,               # one trial = one site x season
		plot_id  = paste0(r2$Site, "_", r2$PLOT),
		rep = as.integer(r2$REP),
		country = "Nigeria",
		site = r2$Site,                   # D23 / WB_South / Ile_Ife
		on_farm = FALSE,
		is_survey = FALSE,
		irrigated = FALSE,                # rainfed (Methods)
		crop = "cassava",
		variety = r2$VAR,
		treatment = paste(r2$VAR, r2$SIZE, r2$Orientation, r2$FERT),
		stake_orientation = r2$Orientation,           # horizontal / slanted / vertical
		## stake diameter class midpoints (small = 15-24 mm, large = 25-40 mm)
		stake_diameter = unname(c(small=20, large=33)[r2$SIZE]),
		N_fertilizer = ifelse(fert, 75, 0),           # kg/ha, elemental (Methods)
		P_fertilizer = ifelse(fert, 20, 0),           # kg/ha, elemental P (not P2O5)
		K_fertilizer = ifelse(fert, 90, 0),           # kg/ha, elemental K (not K2O)
		fertilizer_type = ifelse(fert, "NPK;urea;KCl", "none"),
		plant_density = as.numeric(r2$plt_ha_52),     # plants/ha at harvest (52 WAP)
		yield = (as.numeric(r2$FRYield) + as.numeric(r2$BRYield)) * 1000, # gross fresh root yield (useful + bad), Mg/ha -> kg/ha
		yield_marketable = as.numeric(r2$FRYield) * 1000,                 # useful fresh root yield, Mg/ha -> kg/ha
		yield_part = "roots",
		yield_moisture = (1 - dm_prop) * 100,         # % moisture of the fresh root yield
		dmy_storage = as.numeric(r2$FRYield) * dm_prop * 1000,            # useful dry root yield, kg/ha
		storage_density = as.numeric(r2$no_useful_roots_plot) / 20 * 10000   # roots/ha (net plot = 20 m2)
	)

	## geography and dates by site (coordinates and dates from the publication)
	lon   <- c(D23=3.90360, WB_South=3.88287, Ile_Ife=4.5594)
	lat   <- c(D23=7.49238, WB_South=7.48847, Ile_Ife=7.5527)
	pdate <- c(D23="2016-05-09", WB_South="2016-05-11", Ile_Ife="2016-09-27")
	hdate <- c(D23="2017-06-04", WB_South="2017-06-06", Ile_Ife="2017-09-25")
	ife <- r2$Site == "Ile_Ife"

	d$adm1 <- ifelse(ife, "Osun", "Oyo")
	d$adm2 <- ifelse(ife, "Ife Central", "Ibadan")
	d$location <- ifelse(ife, "Obafemi Awolowo University, Ile-Ife", "IITA HQ, Ibadan")
	d$longitude <- unname(lon[r2$Site])
	d$latitude  <- unname(lat[r2$Site])
	d$geo_from_source <- TRUE
	d$planting_date <- unname(pdate[r2$Site])
	d$harvest_date  <- unname(hdate[r2$Site])

	## time series -> long records (record_id, DAP, variable, value)
	d$record_id <- 1:nrow(d)

	## turn a set of wide time columns into long records
	to_long <- function(m, weeks, varname) {
		out <- data.frame(
			record_id = rep(d$record_id, times=ncol(m)),
			DAP = as.integer(rep(weeks, each=nrow(m)) * 7),   # weeks after planting -> days
			variable = varname,
			value = as.numeric(unlist(m, use.names=FALSE))
		)
		out[!is.na(out$value), ]
	}

	wk_ha  <- c(6, 8, 12, 16, 20, 24, 52)     # weeks with plant counts (plt_ha)
	wk_pht <- c(6, 8, 12, 16, 20, 24)         # weeks with plant height

	dens <- to_long(r2[, paste0("plt_ha_", wk_ha)], wk_ha, "plant_density")   # plants/ha
	pht  <- to_long(r2[, paste0("PHT", wk_pht)], wk_pht, "plant_height")      # cm

	## stems/ha = mean shoots per plant (NSP) x plants per ha (plt_ha), for weeks
	nsp <- as.matrix(r2[, paste0("NSP", wk_ha)]) * as.matrix(r2[, paste0("plt_ha_", wk_ha)])
	stems <- to_long(nsp, wk_ha, "stem_density")

	dlong <- rbind(dens, pht, stems)

	carobiner::write_files(path, meta, d, long=dlong, notes=notes)
}

