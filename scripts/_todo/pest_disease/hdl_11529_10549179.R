# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# lodging: visual plot lodging score at 62-65 DAS (%)
# wb_visual_severity: plot-level visual wheat blast severity (%)
# wb_disease_index: calculated wheat blast disease index, incidence x severity / 100 (%)

carob_script <- function(path) {

"
Replication Data for: Mix and manage: Cultivar mixtures can maintain yield under high wheat blast disease pressure

Wheat blast disease, which began in South America, has now spread to Asia and Africa, posing a serious threat to food security. The first outbreak in Bangladesh occurred in 2016, leading to the release of the blast-resistant wheat variety BARI Gom 33. Although seeds for this variety are limited, it remains crucial due to the ongoing threat of the disease. Our research assessed using BARI Gom 33 in mixture with other varieties under high disease pressure. Over three growing seasons, we tested combinations of BARI Gom 26, BARI Gom 30, and BARI Gom 33 to evaluate disease symptoms and crop yield.
"

	issues <- "
	Two wheat blast severity values at ZGS 85 exceed 100% (Rawdata1Y plot 9: 100.44%; Rawdata2Y plot 33: 108.10%); kept as recorded.
	Exact harvest dates are unrecorded; harvest_date is the harvest year (\"2019\", \"2020\", \"2021\") after March ZGS 85 scoring.
	Both surface irrigation (3 dates) and daily sprinkler from heading were used; irrigation_method=\"sprinkler\" (single terminag value) with surface dates in irrigation_dates.
	"

	notes <- "
	Three-season (2018-19 to 2020-21) split-plot wheat cultivar-mixture trial at RARS/BWMRI Jashore, Bangladesh (Krupnik et al. 2024, doi:10.1016/j.cropro.2024.106831).
	Main plots: fungicide (6 sprays Nativo 75 WG = tebuconazole + trifloxystrobin) vs none; subplots: 10 pure stands/mixtures of BARI Gom 26/30/33 (5 reps, 300 plots).
	Yield from Kg/ha with matching moisture (col 53 Ave, not col 47 TGW moisture); basal + top-dress fertilizers converted to elemental N, P, K, S, B.
	Plot-level wheat blast and Bipolaris leaf blight (helminthosporium sativum leaf) across ZGS 75/80/85 are in long with scoring dates.
	Not processed: Rawdata1Y/2Y/3Y: plant-level spikelet and flag-leaf scores for 30 tagged plants/plot (plot means are in long).
	Not processed: Agdata1Y/2Y/3Y: moisture- and lodging-loss-adjusted yields (measured yield, yield_moisture, lodging kept), border inoculation dates, BpLB AUDPC (derivable from dated BpLB in long).
	"

	uri <- "hdl:11529/10549179"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT; BWMRI; Embrapa",
		publication = "doi:10.1016/j.cropro.2024.106831",
		project = NA,
		design = "split plot",
		data_type = "experiment",
		treatment_vars = "variety;fungicide_used;fungicide_product",
		response_vars = "yield;seed_weight;heading_days",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 90,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "221002 1st, 2nd and 3rd years data of Cultivar Mixture Trial_Jashore.xlsx"]

	r1a <- carobiner::read.excel(f1, sheet="Agdata1Y", col_names=FALSE)
	r1b <- carobiner::read.excel(f1, sheet="Agdata2Y", col_names=FALSE)
	r1c <- carobiner::read.excel(f1, sheet="Agdata3Y", col_names=FALSE)
	r2a <- carobiner::read.excel(f1, sheet="Rawdata1Y")
	r2b <- carobiner::read.excel(f1, sheet="Rawdata2Y")
	r2c <- carobiner::read.excel(f1, sheet="Rawdata3Y")

	# Expand BG26/BG30/BG33 cultivar codes to full names and normalize spacing
	clean_var <- function(x) {
		x <- trimws(as.character(x))
		x <- gsub("BG26", "BARI Gom 26", x, fixed=TRUE)
		x <- gsub("BG30", "BARI Gom 30", x, fixed=TRUE)
		x <- gsub("BG33", "BARI Gom 33", x, fixed=TRUE)
		x <- gsub("(?<=30)\\(", " (", x, perl=TRUE)
		x <- gsub("\\+", " + ", x)
		gsub("\\s+", " ", trimws(x))
	}

	# Extract fungicide application dates (DD-MM-YYYY) from column headers 32..37
	parse_fung_dates <- function(hdrs) {
		m <- regmatches(hdrs, regexpr("[0-9]{2}-[0-9]{2}-[0-9]{4}", hdrs))
		paste(as.character(as.Date(m, format="%d-%m-%Y")), collapse="; ")
	}

	one_year <- function(r_ag, r_raw) {
		if (!grepl("Kg/ha", as.character(r_ag[3, 50]))) stop("yield column moved")
		n <- nrow(r_ag)
		rows <- 4:n
		plot <- as.numeric(as.character(r_ag[rows, 1]))
		keep <- !is.na(plot)
		rows <- rows[keep]
		plot <- plot[keep]

		variety <- clean_var(r_ag[rows, 4])
		fung <- trimws(as.character(r_ag[rows, 3]))
		fung_used <- fung == "Fungicide"
		fung_dates_str <- parse_fung_dates(as.character(unlist(r_ag[3, 32:37])))

		as_date <- function(x) as.character(as.Date(as.numeric(as.character(x)), origin="1899-12-30"))
		pdate <- as_date(r_ag[rows, 7])
		tddate <- as_date(r_ag[rows, 14])
		irr_dates <- paste(as_date(r_ag[rows, 15]), as_date(r_ag[rows, 16]), as_date(r_ag[rows, 17]), sep="; ")
		weed_dates <- paste(as_date(r_ag[rows, 19]), as_date(r_ag[rows, 20]), sep="; ")
		trial_yr <- substr(pdate[1], 1, 4)
		harv_yr <- as.character(as.integer(trial_yr) + 1L)

		# Basal: urea 150, TSP 135, MoP 110, gypsum 110, boric acid 6.5 kg/ha; top-dress: urea 75 kg/ha
		d <- data.frame(
			country = "Bangladesh",
			adm1 = "Khulna",
			adm2 = "Jessore",
			location = "Jashore",
			site = "RARS Jashore",
			latitude = as.numeric(as.character(r_ag[rows, 5])),
			longitude = as.numeric(as.character(r_ag[rows, 6])),
			geo_from_source = TRUE,
			trial_id = paste("Jashore", trial_yr, sep="_"),
			plot_id = as.character(as.integer(plot)),
			rep = as.integer(as.numeric(as.character(r_ag[rows, 2]))),
			variety = variety,
			fungicide_used = fung_used,
			fungicide_product = ifelse(fung_used, "tebuconazole;trifloxystrobin", "none"),
			fungicide_times = ifelse(fung_used, 6L, 0L),
			fungicide_dates = ifelse(fung_used, fung_dates_str, NA_character_),
			treatment = paste(variety, fung, sep="; "),
			crop = "wheat",
			planting_date = pdate,
			# Exact harvest date not recorded; harvest is in spring of the following calendar year
			harvest_date = harv_yr,
			plot_area = as.numeric(as.character(r_ag[rows, 38])),
			heading_days = as.numeric(as.character(r_ag[rows, 39])),
			seed_weight = as.numeric(as.character(r_ag[rows, 44])),
			yield_part = "grain",
			yield = as.numeric(as.character(r_ag[rows, 50])),
			# Col 53 is mean grain moisture of the yield sample (col 47 is for the 1000-grain weight sample)
			yield_moisture = as.numeric(as.character(r_ag[rows, 53])),
			lodging = as.numeric(as.character(r_ag[rows, 54])),
			N_fertilizer = (150 + 75) * 0.46,
			N_splits = 2L,
			P_fertilizer = 135 * 0.1923,
			K_fertilizer = 110 * 0.498,
			S_fertilizer = 110 * 0.19,
			B_fertilizer = 6.5 * 0.1748,
			fertilizer_type = "urea;TSP;KCl;gypsum;H3BO3",
			fertilizer_date = paste(pdate, tddate, sep="; "),
			irrigated = TRUE,
			irrigation_method = "sprinkler",
			irrigation_dates = irr_dates,
			weeding_done = TRUE,
			weeding_times = 2L,
			weeding_dates = weed_dates,
			stress = "disease",
			on_farm = FALSE,
			is_survey = FALSE
		)
		d$key_id <- paste(d$trial_id, d$plot_id, sep="_")

		# Long table: plot-level wheat blast and Bipolaris leaf blight across ZGS 75, 80, 85
		rp <- as.character(as.integer(as.numeric(as.character(r_raw[["Plot No"]]))))
		kid <- paste(d$trial_id[1], rp, sep="_")
		sc_dates <- list(
			as.character(as.Date(r_raw[["bplb_1st_Sc_date"]])),
			as.character(as.Date(r_raw[["bplb_2nd_Sc_date"]])),
			as.character(as.Date(r_raw[["bplb_3rd_Sc_date"]]))
		)
		zgs <- c("75", "80", "85")
		blocks <- list()
		for (j in seq_along(zgs)) {
			z <- zgs[j]
			wb_sev <- as.numeric(as.character(r_raw[[paste0(z, "wb_sev_%")]]))
			wb_inc <- as.numeric(as.character(r_raw[[paste0(z, "wb_Inc_%")]]))
			wb_vis <- as.numeric(as.character(r_raw[[paste0(z, "wb_visu-sev%")]]))
			wb_di <- as.numeric(as.character(r_raw[[paste0(z, "wb_di_%")]]))
			bplb <- as.numeric(as.character(r_raw[[paste0(z, "bplb_%")]]))

			blocks[[length(blocks) + 1]] <- data.frame(
				key_id = kid,
				order = as.integer(j),
				date = sc_dates[[j]],
				growth_stage = paste("ZGS", z),
				disease = "wheat blast",
				disease_incidence = ifelse(is.na(wb_inc), NA_character_, as.character(round(wb_inc, 2))),
				disease_severity = ifelse(is.na(wb_sev), NA_character_, as.character(round(wb_sev, 2))),
				severity_scale = "0-100%",
				wb_visual_severity = wb_vis,
				wb_disease_index = wb_di
			)
			blocks[[length(blocks) + 1]] <- data.frame(
				key_id = kid,
				order = as.integer(j),
				date = sc_dates[[j]],
				growth_stage = paste("ZGS", z),
				disease = "helminthosporium sativum leaf",
				disease_incidence = NA_character_,
				disease_severity = ifelse(is.na(bplb), NA_character_, as.character(round(bplb, 2))),
				severity_scale = "0-100%",
				wb_visual_severity = NA_real_,
				wb_disease_index = NA_real_
			)
		}
		long <- do.call(rbind, blocks)
		long <- long[!is.na(long$disease_severity) | !is.na(long$disease_incidence), ]
		list(d=d, long=long)
	}

	y1 <- one_year(r1a, r2a)
	y2 <- one_year(r1b, r2b)
	y3 <- one_year(r1c, r2c)
	d <- rbind(y1$d, y2$d, y3$d)
	long <- rbind(y1$long, y2$long, y3$long)

	d$record_id <- as.integer(seq_len(nrow(d)))
	long$record_id <- as.integer(match(long$key_id, d$key_id))
	long <- long[!is.na(long$record_id), ]
	d$key_id <- NULL
	long$key_id <- NULL

	carobiner::write_files(path, meta, d, long=long, issues = issues, notes = notes)
}
