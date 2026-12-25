# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# trap_insecticide: insecticide applied to the faba bean trap-crop rows ("cyromazine", "none", or "no trap crop")
# leaflet: number of the sampled potato leaflet within the plot (1 to 9)
# feeding_punctures: leafminer feeding punctures counted on one potato leaflet
# adult_trap_count: leafminer adults caught on a yellow sticky trap in the potato rows, per 20 x 20 cm of trap per week

carob_script <- function(path) {

"
Dataset for: Use of faba bean as trap crop on potato crop protection

Habitat manipulation by trap crops establishes a management component which allows to decrease insect pressure in main crop reducing the requirement of chemical pesticides. In the central coast of Peru, leafminer is one of the major biotic constraints in the production of potato (Solanum tuberosum L.), representing the harmfulest pest. Because of there is no information on the use of trap crop on potato crop protection in our conditions, the following research is to assess the effectiveness of faba bean (Vicia faba L.) around potato crop to control leafminer Liriomyza huidobrensis under field conditions. The research was conducted using an experimental randomized block design with six treatments and three replications. The activity of the leafminer (adults/trap, feeding and oviposition stings) was higher in trap crop than potato plots, displaying bean crop is attractive to adults of that specie.
"

	issues <- "
	The tuber yield is in the thesis (per plot, graded in three classes) but not in the deposited data.
	The ten weekly sticky-trap counts are assumed to be on the first ten of the twelve evaluation dates of the leaflet samples. The data give no dates for the traps.
	"

	notes <- "
	Field experiment in field 4 of the CIP station at La Molina, Lima, Peru, in 2009. Randomized complete blocks, six treatments and three replicates.
	The six treatments cross potato with and without insecticide with faba bean trap-crop rows with insecticide, without insecticide, or absent.
	Each plot is 10 rows of 6 m (54 m2). In the trap-crop treatments the six central rows are potato and two rows of faba bean are on each side, hence intercrop_fraction of 0.6. The faba bean was sown on 26 June, two weeks before the potato. Maize was sown on the same day, but the data do not say where.
	Each record is one plot. The weekly larval counts and feeding punctures of nine leaflets per plot, and the weekly sticky-trap counts, are in long.
	The evaluation dates are the Excel date serials in the row below the data on the Larval Infestation sheet, from 2009-07-27 to 2009-10-13. The same sheet gives them as 19, 27, 34, 41, 48, 55, 62, 69, 76 and 83 days after planting, which agrees with the planting date of 8 July 2009 in the thesis.
	The variety, the plot layout, the planting and harvest dates, the coordinates, the elevation, the fertilizer, the irrigation and the insecticides are from the thesis. The faba bean variety was 'Jergona jaspeado'.
	Fertilizer was 110 N, 200 P2O5 and 280 K2O kg/ha, half of the N at planting and the rest at earthing up. P and K were converted to the element.
	The sticky traps were 30 x 15 cm and changed weekly. Adults were counted in three random 5 x 5 cm quadrants per trap side and the counts were scaled to 20 x 20 cm, which is why every recorded value is a whole multiple of 16/3.
	The coordinates in the dataset metadata are -12.083333 and -76.4. The latitude agrees with the thesis, the longitude is 60 km inland of La Molina and was not used.
	NOT PROCESSED
	The Variables sheet. It holds the variable definitions and the treatment descriptions.
	The summary blocks below the data on the Larval Infestation sheet: the sums of the nine leaflets per plot, the treatment means, and the same means per leaflet. They are derived from the data above them, and they number the treatments differently.
	"

	uri <- "doi:10.21223/P3/OX1RXM"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=5,
		data_organization = "CIP; UNALM",
		publication = "hdl:20.500.12996/1414",
		project = "Expanding the rational and biological control of invasive Liriomyza leafminer flies to major horticultural production systems of East Africa",
		design = "Randomized complete blocks with 6 treatments and 3 replicates",
		data_type = "experiment",
		treatment_vars = "insecticide_used;intercropped;trap_insecticide",
		response_vars = "pest_incidence;feeding_punctures;adult_trap_count",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 85
	)

	f <- ff[basename(ff) == "Student thesis data 4 data.xlsx"]
	# the Larval Infestation sheet has the evaluation dates and summary blocks below the data
	r1 <- carobiner::read.excel(f, sheet="Larval Infestation data", col_types="text")
	r2 <- carobiner::read.excel(f, sheet="Feeding data")
	r3 <- carobiner::read.excel(f, sheet="Adult traps")

	# potato was planted on 8 July 2009 and harvested 125 days later (thesis)
	# abamectin was applied to the potato 28, 35, 49, 63, 77 and 91 days after planting
	spray <- paste(as.Date("2009-07-08") + c(28, 35, 49, 63, 77, 91), collapse="; ")
	# the treatment names are explained on the Variables sheet
	trt <- data.frame(
		Treatment = as.character(1:6),
		treatment = c("papa(+)_haba(+)", "papa(+)_haba(-)", "papa(+)", "papa(-)_haba(+)", "papa(-)_haba(-)", "papa(-)"),
		insecticide_used = c(TRUE, TRUE, TRUE, FALSE, FALSE, FALSE),
		insecticide_product = c("abamectin", "abamectin", "abamectin", "none", "none", "none"),
		insecticide_times = c(6L, 6L, 6L, 0L, 0L, 0L),
		insecticide_dates = c(spray, spray, spray, NA, NA, NA),
		intercropped = c(TRUE, TRUE, FALSE, TRUE, TRUE, FALSE),
		intercrops = c("faba bean", "faba bean", NA, "faba bean", "faba bean", NA),
		intercrop_type = c("strip", "strip", NA, "strip", "strip", NA),
		intercrop_fraction = c(0.6, 0.6, NA, 0.6, 0.6, NA),
		trap_insecticide = c("cyromazine", "none", "no trap crop", "cyromazine", "none", "no trap crop")
	)

	d <- data.frame(
		Treatment = rep(trt$Treatment, 3),
		rep = rep(1:3L, each=6),
		trial_id = "La Molina_2009",
		country = "Peru",
		adm1 = "Lima",
		adm2 = "Lima",
		adm3 = "La Molina",
		location = "La Molina",
		# 12 degrees 5' 6" S, 76 degrees 57' W, 240 m (thesis)
		latitude = -12.085,
		longitude = -76.95,
		elevation = 240,
		geo_from_source = FALSE,
		geo_uncertainty = 1000,
		geo_source = "publication",
		crop = "potato",
		variety = "Canchan",
		planting_date = "2009-07-08",
		harvest_date = "2009-11-10",
		plot_length = 6,
		plot_width = 9,
		plot_area = 54,
		row_spacing = 90,
		plant_spacing = 30,
		N_fertilizer = 110,
		P_fertilizer = 200 / 2.29,
		K_fertilizer = 280 / 1.2051,
		fertilizer_times = 2L,
		irrigated = TRUE,
		irrigation_method = "surface",
		irrigation_number = 10L,
		pest_species = "Liriomyza huidobrensis",
		stress = "pests",
		on_farm = FALSE,
		is_survey = FALSE
	)
	d <- merge(d, trt, by="Treatment", all.x=TRUE)
	d$plot_id <- paste(d$Treatment, d$rep, sep="_")
	d$Treatment <- NULL

	# the evaluation dates are Excel serials in the row below the 162 data rows
	dates <- as.character(as.Date(as.numeric(unlist(r1[165, paste0("Infest_", 1:12)])), origin="1899-12-30"))
	r1 <- r1[r1[["Treatment Name"]] %in% trt$treatment, ]

	# larvae recovered and feeding punctures, for 9 leaflets per plot in each of 12 weeks
	d1long <- data.frame(
		plot_id = paste(r1$Treatment, r1$Repetition, sep="_"),
		leaflet = as.integer(r1$Leaflet),
		order = rep(1:12L, each=nrow(r1)),
		date = rep(dates, each=nrow(r1)),
		pest_incidence = as.integer(unlist(r1[, paste0("Infest_", 1:12)])),
		feeding_punctures = as.integer(unlist(r2[, paste0("FeedPunct_", 1:12)]))
	)
	stopifnot(all(paste(r1$Treatment, r1$Repetition, r1$Leaflet) == paste(r2$Treatment, r2$Repetition, r2$Leaflet)))

	# adults caught on the sticky traps in each of the first 10 weeks
	d2long <- data.frame(
		plot_id = paste(r3$Treatment, r3$Repetition, sep="_"),
		leaflet = NA_integer_,
		order = rep(1:10L, each=nrow(r3)),
		date = rep(dates[1:10], each=nrow(r3)),
		adult_trap_count = as.numeric(unlist(r3[, paste0("tramp", 1:10)]))
	)

	dlong <- carobiner::bindr(d1long, d2long)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
