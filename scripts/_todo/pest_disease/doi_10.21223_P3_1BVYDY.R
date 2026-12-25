# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# landscape: vegetation structure of the surrounding landscape ("complex" or "simple")
# conservation_strip: species sown in the two-row strips that separate the sub-plots (maize or Galinsoga parviflora)
# potato_rows: number of potato rows in the sub-plot (2, 4, 8 or 16)
# observation: sequential number of the sampling unit within the sub-plot
# flies_mean: leafminer fly adults that emerged from the sampled larvae, mean per week (count)
# parasitoids_mean: parasitoid adults that emerged from the sampled larvae, mean per week (count)
# pupae_mean: sampled pupae from which nothing emerged, mean per week (count)
# parasitism_overall: parasitized fraction of all larvae sampled in the seven weeks (%)
# parasitism_percent: parasitized fraction of the larvae sampled in one week (%)

carob_script <- function(path) {

"
Replication data for: Effect of Landscape Structure and Intercropping System on the Leafminer Fly Liriomyza huidobrensis Population, Foliar Damage and Parasitism in Potato Agroecosystems of the Cañete Region

Study area. The study was conducted through the winter cropping season (from June to November 2007), in the localities of San Juan de Ihuanco (referred to complex landscape) and Cañete valley (referred to simple landscape) in the Cañete region. These localities are situated 130 km south of Lima, at the central coast of Peru. During the potato vegetation period, the average temperature was 15.6 ºC (13.2-18.0 ºC), with a mean monthly rainfall of 0.6 mm and a relative humidity of >80%. Experimental design. Two experimental fields were installed in each type of landscape with two repetitions for each intercropping system. The intercropping systems consisted of a larger potato plot divided into four sub-plots of 2, 4, 8 and 16 rows of potato (variety Canchan) (0.90 m wide and 10 m long) as host plant of L. huidobrensis separated by 2 rows of conservation strips. The conservation strips consisted either of maize as host of Liriomyza graminivora or the weed Galinsoga parviflora as host of Liriomyza sabaziae. Conservation strips were established one week after potato planting. Standard cultural practices for fertilization, watering and disease control were applied but without insecticide applications.
"

	issues <- "
	The dictionary calls FD1-FD7 'accumulated foliar damage', but they are the weekly percentage of parasitized larvae. They are stored as parasitism_percent.
	In the simple landscape the row summaries (mean flies, mean parasitoids, mean pupae and %Parasitism) do not belong to the weekly counts in the same row for 37 of the 54 records. They are kept as recorded.
	The sampling units within a sub-plot are not identified in the data and were numbered sequentially.
	The number of leaflets or plants sampled is not reported, so the counts cannot be expressed per plant or per area.
	"

	notes <- "
	Field experiment in San Juan de Ihuanco (complex landscape) and San Vicente de Cañete (simple landscape), Cañete, Peru, in the winter season of 2007.
	Potato cv. Canchan in sub-plots of 2, 4, 8 and 16 rows, separated by two-row conservation strips of maize or Galinsoga parviflora, with two repetitions per landscape and strip species.
	Each record is one sampling unit within a sub-plot. Their number is half the number of potato rows (1, 2, 4 and 8) in the simple landscape with Galinsoga strips, and one less than that (1, 1, 3 and 7) in the three other landscape x strip combinations.
	INF1-INF7 are the numbers of leafminer larvae collected per week; they are in long as pest_incidence with order 1 to 7 and timing 'week 1' to 'week 7'.
	FD1-FD7 are the weekly percentage of those larvae that were parasitized. INF x FD / 100 is a whole number in all 714 cells, and in the complex landscape the mean of the seven weekly products equals the recorded mean number of parasitoids, and the mean of INF equals the recorded total mean, for each of the 48 records.
	The mean numbers of flies, parasitoids and pupae are the insects reared from the collected larvae. %Parasitism is their mean parasitoids divided by their sum, for all 102 records.
	Plot size, the row width of 0.90 m, the cropping season, the absence of insecticide and the use of fertilizer, irrigation and disease control are from the dataset description. The amounts of fertilizer were not reported.
	Coordinates are from GeoNames: San Juan de Ihuanco 3929481 and San Vicente de Cañete 3928993. The geospatial metadata of the dataset give -76.45 and -76.40 with a latitude of -13.083333 for both localities, which is 10 km south of San Juan de Ihuanco.
	There is no yield. The experiment measured the leafminer fly population, the damage and the parasitism.
	NOT PROCESSED
	'total mean' in the data file. It is the sum of the mean numbers of flies, parasitoids and pupae.
	"

	uri <- "doi:10.21223/P3/1BVYDY"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP; ICIPE",
		publication = "isbn:978-3-8236-1727-3",
		project = "Tackling Liriomyza leafmining flies: invasive pests of global proportions",
		design = "Sub-plots of 2, 4, 8 and 16 potato rows, in two intercropping systems with two repetitions, in each of two landscapes",
		data_type = "experiment",
		treatment_vars = "landscape;conservation_strip;potato_rows",
		response_vars = "pest_incidence;parasitism_percent;flies_mean;parasitoids_mean;pupae_mean;parasitism_overall",
		carob_contributor = NA,
		carob_LLM = "Claude Opus 5.6",
		carob_date = "202?-??-??",
		carob_completion = 90
	)

	f <- ff[basename(ff) == "subchapter 2.2 _cropping system dataset.xls"]
	r1 <- carobiner::read.excel(f, sheet="Cropping system dataserver")

	sys <- r1[["Cropping system"]]
	# Plot 1 to 4 are the sub-plots of 2, 4, 8 and 16 potato rows
	rows <- as.integer(2^as.integer(r1$Plot))

	d <- data.frame(
		record_id = seq_len(nrow(r1)),
		country = "Peru",
		adm1 = "Lima",
		adm2 = "Cañete",
		landscape = carobiner::replace_values(r1$Landscape, c("C"="complex", "S"="simple")),
		trial_id = r1$Landscape,
		crop = "potato",
		variety = "Canchan",
		treatment = paste(sys, rows, sep="_"),
		conservation_strip = carobiner::replace_values(sys, c("P-G"="Galinsoga parviflora", "P-M"="maize")),
		potato_rows = rows,
		intercropped = sys == "P-M",
		intercrops = ifelse(sys == "P-M", "maize", NA),
		intercrop_type = ifelse(sys == "P-M", "strip", NA),
		rep = as.integer(r1$Repetition),
		plot_id = paste(r1$Landscape, sys, r1$Plot, r1$Repetition, sep="_"),
		row_spacing = 90,
		plot_length = 10,
		plot_width = rows * 0.9,
		plot_area = rows * 0.9 * 10,
		# the winter cropping season ran from June to November 2007
		planting_date = "2007-06",
		harvest_date = "2007-11",
		season = "winter",
		insecticide_used = FALSE,
		irrigated = TRUE,
		on_farm = FALSE,
		is_survey = FALSE,
		stress = "pests",
		pest_species = "Liriomyza huidobrensis",
		flies_mean = as.numeric(r1[["mean flies"]]),
		parasitoids_mean = as.numeric(r1[["mean parasitoids"]]),
		pupae_mean = as.numeric(r1[["mean pupae"]]),
		parasitism_overall = as.numeric(r1[["%Parasitism"]])
	)
	# the sampling units within a sub-plot are not identified in the data
	d$observation <- as.integer(ave(d$record_id, d$plot_id, FUN=seq_along))

	geo <- data.frame(
		trial_id = c("C", "S"),
		location = c("San Juan de Ihuanco", "San Vicente de Cañete"),
		longitude = c(-76.4486, -76.3853),
		latitude = c(-12.9972, -13.0756),
		geo_uncertainty = 5000,
		geo_from_source = FALSE,
		geo_source = "GeoNames"
	)
	d <- merge(d, geo, by="trial_id", all.x=TRUE)
	d$trial_id <- paste(d$location, "2007", sep="_")

	# INF1-INF7 are the weekly numbers of larvae collected, FD1-FD7 the weekly percentage of them that was parasitized
	dlong <- data.frame(
		record_id = rep(seq_len(nrow(r1)), 7),
		order = rep(1:7, each=nrow(r1)),
		timing = paste("week", rep(1:7, each=nrow(r1))),
		pest_incidence = as.integer(unlist(r1[, paste0("INF", 1:7)])),
		parasitism_percent = as.numeric(unlist(r1[, paste0("FD", 1:7)]))
	)

	carobiner::write_files(path, meta, d, long=dlong, issues=issues, notes=notes)
}
