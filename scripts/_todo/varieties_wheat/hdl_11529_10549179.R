# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# variety_fraction: seed proportion of each variety in the plot (%), in the order of "variety"
# lodging: visually estimated share of the plot area that was lodged (%)

carob_script <- function(path) {

"
Replication Data for: Mix and manage: Cultivar mixtures can maintain yield under high wheat blast disease pressure

Wheat blast disease, which began in South America, has now spread to Asia and Africa, posing a serious threat to food security. The first outbreak in Bangladesh occurred in 2016, leading to the release of the blast-resistant wheat variety BARI Gom 33. Although seeds for this variety are limited, it remains crucial due to the ongoing threat of the disease. Our research assessed using BARI Gom 33 in mixture with other varieties under high disease pressure. Over three growing seasons, we tested combinations of BARI Gom 26, BARI Gom 30, and BARI Gom 33 to evaluate disease symptoms and crop yield.
"

issues <- "
	Two wheat blast severities at ZGS 85 exceed 100% (100.4 and 108.1); kept as recorded.
	Lodging of plot 70 in 2019-20 is 65% in Agdata2Y and 66% in Rawdata2Y; Agdata2Y used.
	S_fertilizer and Ca_fertilizer include the S (2%) and Ca (14%) in TSP. Keep?
	The paper calls the design fully randomized; the data label fungicide as the main plot.
"

notes <- "
	Three-season (2018-19 to 2020-21) wheat cultivar-mixture trial at RARS/BWMRI Jashore, Bangladesh.
	Fungicide (6 sprays of Nativo 75 WG) x 10 pure stands and seed mixtures of BARI Gom 26/30/33.
	Five replications and 100 plots per season; border rows were inoculated with wheat blast spores.
	Mixtures were sown and harvested as one crop; seed proportions (%) are in variety_fraction.
	variety_type is \"pure stand\" for one variety and \"mixture\" for two or three varieties.
	yield is the measured grain weight of 2.24 m2 with its own moisture, not the 12% adjusted yield.
	seed_weight is the measured 1000-grain weight; the moisture of that sample is not stored.
	Harvest dates are not recorded; harvest_date is the year of harvest.
	Seed rate, row spacing, plot length and width, and the fungicide rate are from the paper.
	Plot size is 3.6 m2 in all seasons; 40 cells are blank in Agdata2Y.
	irrigation_dates are three flood irrigations and the start of the daily mist sprinkling.
	The Agdata and Rawdata sheets hold the same yield, grain weight, moisture and lodging values.
	MISSING: plant height and the number of spikes per plot are not reported.
	NOT PROCESSED
	Rawdata1Y/2Y/3Y: scores of the 30 tagged plants per plot; their variety is not recorded.
	Rawdata1Y/2Y/3Y: wheat blast disease index and BpLB AUDPC, computed from values in long.
	Rawdata/Agdata: infected spikes per 30 plants (= incidence), and the moisture- and lodging-adjusted yield and grain weight.
	Agdata1Y/2Y/3Y: the six border inoculation dates, which are the same for all plots.
"

	uri <- "hdl:11529/10549179"
	group <- "varieties_wheat"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIMMYT; BWMRI; Embrapa",
		publication = "doi:10.1016/j.cropro.2024.106831",
		project = NA,
		design = "split plot: fungicide as main plot, 10 cultivar stands and mixtures as sub-plot, 5 replications",
		data_type = "on-station experiment",
		treatment_vars = "variety;variety_fraction;fungicide_used",
		response_vars = "yield;seed_weight;heading_days;lodging;disease_severity;disease_incidence",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5",
		carob_date = "202?-??-??",
		carob_completion = 90
	)

	f1 <- ff[basename(ff) == "221002 1st, 2nd and 3rd years data of Cultivar Mixture Trial_Jashore.xlsx"]

	# The Agdata sheets have a three-row header with merged cells, so columns are used by position:
	# 1 plot, 2 replication, 3 fungicide main plot, 4 cultivar mixture, 5 latitude, 6 longitude,
	# 7 sowing date, 14 top-dress date, 15-17 flood irrigation, 18 start of sprinkling,
	# 19-20 weeding, 32-37 fungicide dates (in the header), 38 plot size, 39 days to heading,
	# 44 1000-grain weight, 50 yield, 53 moisture of the yield sample, 54 lodging
	r1a <- carobiner::read.excel(f1, sheet="Agdata1Y", col_names=FALSE)
	r1b <- carobiner::read.excel(f1, sheet="Agdata2Y", col_names=FALSE)
	r1c <- carobiner::read.excel(f1, sheet="Agdata3Y", col_names=FALSE)
	# plot level wheat blast and Bipolaris leaf blight (BpLB) scores at Zadoks growth stage 75, 80 and 85
	r2a <- carobiner::read.excel(f1, sheet="Rawdata1Y")
	r2b <- carobiner::read.excel(f1, sheet="Rawdata2Y")
	r2c <- carobiner::read.excel(f1, sheet="Rawdata3Y")

	vnames <- c(BG26="BARI Gom 26", BG30="BARI Gom 30", BG33="BARI Gom 33")

	# A sub-plot treatment such as "BG26 (67)+BG33 (33)" names the cultivars sown in the plot with
	# their seed proportion (%). The varieties were sown, harvested and measured as one crop, so
	# they stay in one row, with the names in "variety" and the proportions in "variety_fraction"
	mixture <- function(x) {
		s <- strsplit(gsub(" ", "", x), "+", fixed=TRUE)
		data.frame(
			variety = sapply(s, function(i) paste(vnames[substr(i, 1, 4)], collapse=";")),
			variety_fraction = sapply(s, function(i) paste(gsub("[^0-9]", "", substring(i, 5)), collapse=";")),
			variety_type = ifelse(lengths(s) > 1, "mixture", "pure stand")
		)
	}

	one_season <- function(r_ag, r_raw) {
		# the six fungicide application dates are in the third header row of columns 32 to 37
		hdr <- unlist(r_ag[3, 32:37])
		fdates <- regmatches(hdr, regexpr("[0-9]{2}-[0-9]{2}-[0-9]{4}", hdr))
		r_ag <- r_ag[-c(1:3), ]
		mix <- mixture(r_ag[, 4])
		fung <- trimws(r_ag[, 3]) == "Fungicide"
		pdate <- carobiner::parse_dates(r_ag[, 7])
		year <- as.integer(substr(pdate, 1, 4))

		d <- data.frame(
			country = "Bangladesh",
			adm1 = "Khulna",
			adm2 = "Jessore",
			location = "Jashore",
			site = "RARS Jashore",
			latitude = as.numeric(r_ag[, 5]),
			longitude = as.numeric(r_ag[, 6]),
			geo_from_source = TRUE,
			trial_id = paste0("Jashore_", year, "-", substr(year + 1, 3, 4)),
			plot_id = r_ag[, 1],
			rep = as.integer(r_ag[, 2]),
			crop = "wheat",
			# wheat sown in December in Bangladesh is a rabi (dry winter) season crop
			season = "rabi",
			variety = mix$variety,
			variety_fraction = mix$variety_fraction,
			variety_type = mix$variety_type,
			treatment = paste(trimws(r_ag[, 4]), trimws(r_ag[, 3]), sep="; "),
			fungicide_used = fung,
			fungicide_product = ifelse(fung, "tebuconazole;trifloxystrobin", "none"),
			fungicide_times = ifelse(fung, 6L, 0L),
			fungicide_dates = ifelse(fung, paste(carobiner::parse_dates(fdates, order="dmy"), collapse="; "), NA),
			# Nativo 75 WG was applied at 297 g ai/ha per application (paper)
			fungicide_amount = ifelse(fung, 0.297, 0),
			planting_date = pdate,
			# the harvest dates are not recorded; the crop matured in early April (paper)
			harvest_date = as.character(year + 1L),
			# all plots were 1.8 m long with 10 rows 0.2 m apart (paper); 40 cells are blank in Agdata2Y
			plot_area = 3.6,
			plot_length = 1.8,
			plot_width = 2,
			row_spacing = 20,
			seed_rate = 120,
			heading_days = as.numeric(r_ag[, 39]),
			seed_weight = as.numeric(r_ag[, 44]),
			yield_part = "grain",
			yield = as.numeric(r_ag[, 50]),
			# column 53 is the mean moisture of the yield sample (column 47 is for the 1000-grain weight sample)
			yield_moisture = as.numeric(r_ag[, 53]),
			lodging = as.numeric(r_ag[, 54]),
			# basal urea 150, TSP 135, KCl 110, gypsum 110 and boric acid 6.5 kg/ha; 75 kg/ha urea as top dress
			N_fertilizer = (150 + 75) * 0.46,
			P_fertilizer = 135 * 0.1923,
			K_fertilizer = 110 * 0.498,
			S_fertilizer = 135 * 0.02 + 110 * 0.19,
			B_fertilizer = 6.5 * 0.1748,
			Ca_fertilizer = 135 * 0.14 + 110 * 0.22,
			fertilizer_amount = 150 + 135 + 110 + 110 + 6.5 + 75,
			fertilizer_type = "urea;TSP;KCl;gypsum;H3BO3",
			N_splits = 2L,
			fertilizer_date = paste(pdate, carobiner::parse_dates(r_ag[, 14]), sep="; "),
			irrigated = TRUE,
			irrigation_method = "flood;sprinkler",
			# the three flood irrigations (columns 15-17) and the start of the daily mist
			# sprinkling (column 18), in chronological order
			irrigation_dates = paste(carobiner::parse_dates(r_ag[, 15]), carobiner::parse_dates(r_ag[, 16]),
				carobiner::parse_dates(r_ag[, 18]), carobiner::parse_dates(r_ag[, 17]), sep="; "),
			weeding_done = TRUE,
			weeding_times = 2L,
			weeding_dates = paste(carobiner::parse_dates(r_ag[, 19]), carobiner::parse_dates(r_ag[, 20]), sep="; "),
			stress = "disease",
			on_farm = FALSE,
			is_survey = FALSE
		)
		d$key_id <- paste(d$trial_id, d$plot_id, sep="_")

		# wheat blast was scored twice (a visual plot score and the infected spikelets of 30 tagged
		# spikes) and BpLB once, at each of the three growth stages; the scoring dates are per plot
		key <- paste(d$trial_id[1], as.integer(r_raw[["Plot No"]]), sep="_")
		sdates <- list(as.Date(r_raw[["bplb_1st_Sc_date"]]), as.Date(r_raw[["bplb_2nd_Sc_date"]]),
			as.Date(r_raw[["bplb_3rd_Sc_date"]]))
		zgs <- c("75", "80", "85")
		blocks <- list()
		for (i in 1:3) {
			z <- zgs[i]
			base <- data.frame(key_id=key, order=i, date=as.character(sdates[[i]]),
				growth_stage=paste("ZGS", z), severity_scale="0-100%")
			blocks[[length(blocks)+1]] <- data.frame(base,
				disease = "wheat blast",
				method = "infected spikelets of 30 tagged spikes",
				disease_incidence = as.character(round(r_raw[[paste0(z, "wb_Inc_%")]], 2)),
				disease_severity = as.character(round(r_raw[[paste0(z, "wb_sev_%")]], 2))
			)
			blocks[[length(blocks)+1]] <- data.frame(base,
				disease = "wheat blast",
				method = "visual plot score",
				disease_incidence = NA_character_,
				disease_severity = as.character(round(r_raw[[paste0(z, "wb_visu-sev%")]], 2))
			)
			blocks[[length(blocks)+1]] <- data.frame(base,
				disease = "helminthosporium sativum leaf",
				method = "diseased flag leaf area of 30 tagged plants",
				disease_incidence = NA_character_,
				disease_severity = as.character(round(r_raw[[paste0(z, "bplb_%")]], 2))
			)
		}
		long <- do.call(rbind, blocks)
		list(d=d, long=long)
	}

	s1 <- one_season(r1a, r2a)
	s2 <- one_season(r1b, r2b)
	s3 <- one_season(r1c, r2c)
	d <- rbind(s1$d, s2$d, s3$d)
	long <- rbind(s1$long, s2$long, s3$long)

	stopifnot(!anyDuplicated(d$key_id), all(long$key_id %in% d$key_id))
	d$record_id <- 1:nrow(d)
	long$record_id <- d$record_id[match(long$key_id, d$key_id)]
	d$key_id <- NULL
	long$key_id <- NULL

	carobiner::write_files(path, meta, d, long=long, issues=issues, notes=notes)
}
