# R script for "carob"
# license: GPL (>=3)

carob_script <- function(path) {

"
Replication Data for: Increasing paddy yields and improving farm management: results from participatory experiments with good agricultural practices (GAP) in Tanzania

Rice is an increasingly important commodity in sub-Saharan Africa. In Tanzania, the rice yield gap is as high as 87%, due to a combination of production constraints and sub-optimal crop management. Reducing this yield gap may be partly achieved through the introduction and dissemination of good agricultural practices (GAP). We conducted 18 farmer-managed on-farm trials in Tanzania, to test a set of GAP components against conventional farmers' practices (FP) for two consecutive growing seasons in 2013 and 2014. The objectives were: (1) to understand farmers' capabilities in implementing GAP; (2) to acquire better insights into the merits, relevance and suitability of individual GAP components; and (3) to provide a case study showing that exposure to good practices combined with the farmers' own experimentations can serve to improve and, trigger a positive change in the participating farmers' crop management. Compared to the farmers' own practices, average yield increases of 1 t paddy ha−1 in 2013 and 2.7 t ha−1 in 2014 were achieved when following GAP. These yield advantages were mainly obtained by a higher panicle number, improved harvest index and improved weed control. Farmers experienced difficulties with land levelling, planting or sowing in lines and using rotary weeders, but they were convinced that these technologies are important to boost their rice yields. The case of Tanzania shows that paddy yields can be substantially improved by GAP and that adoption of GAP by smallholder rice farmers can be triggered by stimulating experimentations with such practices on their own farms.
"

issues <- "
	The weed biomass in the file for 2014 is the same as for 2013 for all 36 plots, and not the 2014 means in the paper; removed for 2014.
	Farmer practice: the text of the paper says that no fertilizer was used (used here); Table 1 mentions small rates for some farmers.
	N rate of the GAP plots in 2013 is not known: urea is given in kg per plot, but the plot sizes are not.
	Yields of farmer F14 in 2014 go from 1.3 t/ha (FP) to 8.5 t/ha (GAP).
"

notes <- "
	On-farm trials with 18 farmers; each has a farmer practice (FP) and a good agricultural practices (GAP) plot.
	Methods from Senthilkumar et al. (2018); fertilizer, planting method, weeding and herbicides of GAP by farmer from questionnaires 1 and 3.
	GAP 2013: only urea in two splits (F12: one); no DAP was available. F5 also used Minjingu rock phosphate (P is NA).
	GAP 2014: 80 kg N and 40 kg P2O5 per ha; DAP at planting, urea after 20 and 40 days.
	GAP has 20 x 20 cm spacing, transplanted if irrigated and direct seeded in lines if rainfed.
	F12 changed from rainfed to irrigated in 2014, and F18 from direct seeding to transplanting.
	Weed biomass is oven-dried; g/m2 to kg/ha. Panicles per m2 to head_density.
	Village coordinates are approximate.
	MISSING: plot sizes, planting method and varieties of FP by farmer, exact dates (the season is February to June).
	NOT PROCESSED: questionnaires 2, 4, 5 and 6 (opinions, adoption, and yields estimated by farmers).
"

	uri <- "doi:10.7910/DVN/55WLAD"
	group <- "agronomy"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "AfricaRice",
		publication = "doi:10.1007/s10333-018-0666-7",
		project = "SARD-SC;Africa RISING",
		design = "paired plots, farmers as replicates",
		data_type = "on-farm experiment",
		treatment_vars = "treatment;N_fertilizer;P_fertilizer;fertilizer_used",
		response_vars = "yield;head_density;plant_height;seed_weight;dmy_weeds;harvest_index",
		carob_contributor = NA,
		carob_date = "202?-??-??",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 80
	)

	f1 <- ff[basename(ff) == "Trial1_2013.xls"]
	f2 <- ff[basename(ff) == "Trial2_2014.xls"]
	f3 <- ff[basename(ff) == "Questionnaire1_2013.xls"]
	f4 <- ff[basename(ff) == "Questionnaire3_2014.xls"]

	r1 <- carobiner::read.excel(f1)
	r2 <- carobiner::read.excel(f2)
	r3 <- carobiner::read.excel(f3)
	r4 <- carobiner::read.excel(f4)

	# _1 is farmer practice, _2 is GAP
	d1 <- data.frame(
		farmer = r1$q1,
		planting_date = "2013-02",
		harvest_date = "2013-06",
		treatment = rep(c("FP", "GAP"), each=nrow(r1)),
		yield = c(r1$q3_1, r1$q3_2) * 1000,
		head_density = c(r1$q4_1, r1$q4_2) * 10000,
		plant_height = c(r1$q5_1, r1$q5_2),
		seed_weight = c(r1$q6_1, r1$q6_2),
		dmy_weeds = c(r1$q7_1, r1$q7_2) * 10
	)

	# q7 (weeds) has the values of 2013
	d2 <- data.frame(
		farmer = r2$q1,
		planting_date = "2014-02",
		harvest_date = "2014-06",
		treatment = rep(c("FP", "GAP"), each=nrow(r2)),
		yield = c(r2$q3_1, r2$q3_2) * 1000,
		head_density = c(r2$q4_1, r2$q4_2) * 10000,
		plant_height = c(r2$q5_1, r2$q5_2),
		seed_weight = c(r2$q6_1, r2$q6_2),
		harvest_index = c(r2$q8_1, r2$q8_2) * 100
	)

	# management of the GAP plots. Question numbers: 13 direct sowing in lines, 15 transplanting,
	# 18 basal fertilizer, 19 and 20 top dressing, 22 herbicide, 23 and 24 rotary weeding, 25 and 26 hand weeding
	d3 <- data.frame(
		farmer = r3$q_3,
		planting_date = "2013-02",
		adm3 = carobiner::fix_name(r3$q_1, "title"),
		location = carobiner::fix_name(r3$q_2, "title"),
		irrigated = r3$q_4 == "IL",
		planting_method = ifelse(r3$q15_1 == 1, "transplanting", "direct seeding"),
		fertilizer_type = ifelse(r3$q18_1 == 1, "urea;Minjingu", "urea"),
		N_fertilizer = NA,
		P_fertilizer = ifelse(r3$q18_1 == 1, NA, 0),
		N_splits = as.integer(r3$q19_1 == 1) + as.integer(r3$q20_1 == 1),
		herbicide = r3$q22_1 == 1,
		herbicide_product = ifelse(r3$q22_1 == 1, "2,4-D", "none"),
		rotary = r3$q23_1 == 1 | r3$q24_1 == 1,
		hand = r3$q25_1 == 1 | r3$q26_1 == 1
	)

	d4 <- data.frame(
		farmer = r4$q_3,
		planting_date = "2014-02",
		adm3 = carobiner::fix_name(r4$q_1, "title"),
		location = carobiner::fix_name(r4$q_2, "title"),
		irrigated = r4$q_4 == "IL",
		planting_method = ifelse(r4$q15_1 == 1, "transplanting", "direct seeding"),
		fertilizer_type = "DAP;urea",
		N_fertilizer = 80,
		P_fertilizer = 40 / 2.29,
		N_splits = 3L,
		herbicide = r4$q22_1 == 1,
		herbicide_product = ifelse(r4$q22_1 != 1, "none", ifelse(grepl("round up", r4$q22_2), "glyphosate;2,4-D", "2,4-D")),
		rotary = r4$q23_1 == 1 | r4$q24_1 == 1,
		hand = r4$q25_1 == 1 | r4$q26_1 == 1
	)

	d <- carobiner::bindr(d1, d2)
	d <- merge(d, rbind(d3, d4), by=c("farmer", "planting_date"), all.x=TRUE)

	d$K_fertilizer <- 0
	d$fertilizer_used <- d$treatment == "GAP"
	d$herbicide_used <- d$herbicide
	d$weeding_method <- ifelse(d$rotary & d$hand, "rotary weeder;manual",
		ifelse(d$rotary, "rotary weeder", ifelse(d$hand, "manual", "none")))
	d$variety <- "SARO5"
	d$row_spacing <- 20
	d$plant_spacing <- 20
	d$herbicide <- d$rotary <- d$hand <- NULL

	# the questionnaires describe the GAP plots only
	fp <- d$treatment == "FP"
	d[fp, c("N_fertilizer", "P_fertilizer")] <- 0
	d$N_splits[fp] <- 0L
	d$fertilizer_type[fp] <- "none"
	d[fp, c("planting_method", "herbicide_used", "herbicide_product", "weeding_method", "variety", "row_spacing", "plant_spacing")] <- NA

	geo <- data.frame(
		location = c("Mkula", "Msufini", "Ichonde", "Kisawasawa", "Idete", "Namwawala"),
		latitude = c(-7.783, -7.817, -7.917, -7.867, -8.067, -8.150),
		longitude = c(36.900, 36.883, 36.850, 36.883, 36.500, 36.383)
	)
	d <- merge(d, geo, by="location", all.x=TRUE)

	d$country <- "Tanzania"
	d$adm1 <- "Morogoro"
	d$adm2 <- "Kilombero"
	d$geo_from_source <- FALSE
	d$geo_uncertainty <- 5000

	d$trial_id <- paste(d$farmer, substr(d$planting_date, 1, 4), sep="_")
	d$plot_id <- paste(d$trial_id, d$treatment, sep="_")
	d$farmer <- NULL
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$crop <- "rice"
	d$yield_part <- "grain"
	d$yield_moisture <- 14

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
