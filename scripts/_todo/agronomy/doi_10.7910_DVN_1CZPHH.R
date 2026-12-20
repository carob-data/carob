# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# spikelets_per_panicle: number of spikelets per panicle (count)
# spikelet_density: number of spikelets per square meter (count/m2)
# dmy_stage: stage-wise total above-ground dry matter in long table (kg/ha)
# specific_leaf_weight: specific leaf weight as recorded in long table (documented as g/cm2; values 40-70)
# yellow_leaf_dw: senesced (yellow) leaf dry weight in long table (g; sample basis unclear)


carob_script <- function(path) {

"
N management trial

N management trial in DSR
"

	issues <- "
	N treatments N0-N4 rates/timing and coded varieties V1/V2 are undocumented; N_fertilizer left missing.
	Confirm whether RDM \"Date Start\"/\"Date End\" represent actual planting and harvest dates.
	SLW unit documented as g/cm2 but values (40-70) suggest another unit; kept as recorded.
	grain_N ranges 8.8-14.1 mg/g (some below terminag valid_min 10); kept as recorded.
"

	notes <- "
	Dry direct-seeded rice N-management trial at IRRI (2016 DS & WS; 5 N levels x 2 varieties x 4 reps); WS rep matched from DS plot layout.
	GY t/ha x 1000 -> kg/ha; TB g/m2 x 10 -> kg/ha; PN/m2 x 10000 -> head_density /ha; HI/GFP fractions -> %; N % x 10 -> mg/g.
	Stage-wise measurements (PI, BT, FL, FL+15, PM, MT) stored in long (growth_stage lacks DAS/dates; stage biomass stored as dmy_stage).
	IRRI Upland farm georeferenced to Los Banos, Laguna (14.1675, 121.2536; geo_from_source = FALSE).
	Missing: P/K fertilizer rates, seed rate, irrigation regime, and yield moisture basis not documented.
	Not processed: Per-sample organ weights (STEM, GLA, DW_GLA, Y_L, Rachis, filled/unfilled grain weights/counts), WS stage \"PN\" counts, and unnamed 10-value PH column.
"

	uri <- "doi:10.7910/DVN/1CZPHH"
	group <- "agronomy"
	ff  <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "IRRI",
		publication = NA,
		project = NA,
		design = NA,
		data_type = "experiment",
		treatment_vars = "N_fert_level;variety",
		response_vars = "yield;dmy_total;harvest_index;head_density;seed_weight;grain_fill",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Gemini 4 Neon",
		carob_completion = 65,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "2016 DS.xlsx"]
	f2 <- ff[basename(ff) == "2016 WS.xlsx"]

	# two header rows; columns are referenced by position (header names in comments)
	r1 <- carobiner::read.excel(f1, sheet="Sheet1", col_names=FALSE, skip=2)
	r2 <- carobiner::read.excel(f2, sheet="summary", col_names=FALSE, skip=2)

	d1 <- data.frame(
		season = "dry",
		N_fert_level = r1[[1]],
		variety = r1[[2]],
		rep = as.integer(r1[[3]]),
		plot_id = as.character(r1[[4]]),
		yield = r1[[39]] * 1000,                # GY t/ha
		dmy_total = r1[[53]] * 10,              # TB_m2 g/m2
		harvest_index = r1[[54]] * 100,
		head_density = r1[[55]] * 10000,       # PN_m2 panicles/m2
		spikelet_density = r1[[56]],
		spikelets_per_panicle = r1[[57]],
		grain_fill = r1[[58]] * 100,
		seed_weight = r1[[59]],                 # 1000-grain weight g
		# straw and grain N %, stored as text in the sheet
		residue_N = as.numeric(r1[[61]]) * 10,
		grain_N = as.numeric(r1[[62]]) * 10,
		planting_date = "2016-01-12",
		harvest_date = "2016-05-04"
	)

	rep_lookup <- unique(d1[, c("plot_id", "rep")])

	d2 <- data.frame(
		season = "wet",
		N_fert_level = r2[[1]],
		variety = r2[[2]],
		plot_id = as.character(r2[[3]]),
		yield = r2[[17]] * 1000,                # GY t/ha
		dmy_total = r2[[18]] * 10,              # TB g/m2
		harvest_index = r2[[19]] * 100,
		head_density = r2[[20]] * 10000,       # PN /m2
		spikelets_per_panicle = r2[[21]],
		spikelet_density = r2[[22]],
		grain_fill = r2[[23]] * 100,
		seed_weight = r2[[24]],                 # 1000-GW g
		planting_date = "2016-06-15",
		harvest_date = "2016-10-04"
	)
	d2 <- merge(d2, rep_lookup, by="plot_id", all.x=TRUE)

	d <- carobiner::bindr(d1, d2)
	d$treatment <- paste(d$N_fert_level, d$variety, sep="_")
	d$trial_id <- paste0("2016", d$season)
	d$record_id <- 1:nrow(d)

	d$crop <- "rice"
	d$yield_part <- "grain"
	d$planting_method <- "direct seeding"
	d$on_farm <- FALSE
	d$is_survey <- FALSE
	d$country <- "Philippines"
	d$adm1 <- "Laguna"
	d$location <- "IRRI, Los Banos"
	d$site <- "Upland farm"
	d$latitude <- 14.1675
	d$longitude <- 121.2536
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 2000
	d$geo_source <- "gazetteer"

	# stage-wise observations
	stack <- function(r, plotcol, cols, stages, var, mult=1) {
		do.call(rbind, lapply(seq_along(cols), function(i) {
			data.frame(plot_id = as.character(r[[plotcol]]),
				growth_stage = stages[i], variable = var, value = r[[cols[i]]] * mult)
		}))
	}
	st5 <- c("MT", "PI", "FL", "FL+15", "PM")
	st4 <- c("PI", "FL", "FL+15", "PM")
	st6 <- c("MT", "PI", "BT", "FL", "FL+15", "PM")
	L1 <- rbind(
		stack(r1, 4, 5:6, c("PI", "FL"), "plant_height"),
		stack(r1, 4, 7:10, st4, "dmy_stage", 10),
		stack(r1, 4, 11:14, st4, "LAI"),
		stack(r1, 4, 15:18, st4, "specific_leaf_weight"),
		stack(r1, 4, 19:22, st4, "yellow_leaf_dw"),
		stack(r1, 4, 23:27, st5, "SPAD"),
		stack(r1, 4, 28:32, st5, "NDVI"),
		stack(r1, 4, 33:38, st6, "frac_int_radiation")
	)
	L1$trial_id <- "2016dry"
	L2 <- rbind(
		stack(r2, 3, 25:29, st5, "SPAD"),
		stack(r2, 3, 30:34, st5, "NDVI"),
		stack(r2, 3, 35:36, c("PI", "FL"), "plant_height"),
		stack(r2, 3, 42:47, st6, "frac_int_radiation")
	)
	L2$trial_id <- "2016wet"
	L <- rbind(L1, L2)
	dlong <- reshape(L, direction="wide", idvar=c("trial_id", "plot_id", "growth_stage"), timevar="variable")
	names(dlong) <- gsub("^value\\.", "", names(dlong))
	dlong <- merge(dlong, d[, c("trial_id", "plot_id", "record_id")], by=c("trial_id", "plot_id"))
	dlong$trial_id <- dlong$plot_id <- NULL
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
