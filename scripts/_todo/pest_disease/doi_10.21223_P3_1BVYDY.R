# R script for "carob"
# license: GPL (>=3)

## NEW VARIABLES
# landscape: surrounding landscape vegetation structure (complex or simple)
# conservation_strip: plant species in the 2-row conservation strip (Galinsoga parviflora or maize)
# potato_rows: number of potato rows in the subplot (2, 4, 8, or 16)
# observation: sequential index of unnamed sampling rows within landscape x system x plot x repetition
# flies_mean: mean emerged adult leafminer flies over seven sampling weeks (count/week)
# parasitoids_mean: mean emerged adult parasitoids over seven sampling weeks (count/week)
# pupae_mean: mean unemerged pupae over seven sampling weeks (count/week)
# parasitism_overall: overall percent parasitism across seven sampling weeks (%)
# parasitism_percent: weekly percent parasitism in long (%, from FD1-FD7)

carob_script <- function(path) {

"
Replication data for: Effect of Landscape Structure and Intercropping System on the Leafminer Fly Liriomyza huidobrensis Population, Foliar Damage and Parasitism in Potato Agroecosystems of the Cañete Region

Study area. The study was conducted through the winter cropping season (from June to November 2007), in the localities of San Juan de Ihuanco (referred to complex landscape) and Cañete valley (referred to simple landscape) in the Cañete region. These localities are situated 130 km south of Lima, at the central coast of Peru. During the potato vegetation period, the average temperature was 15.6 ºC (13.2-18.0 ºC), with a mean monthly rainfall of 0.6 mm and a relative humidity of >80%. Experimental design. Two experimental fields were installed in each type of landscape with two repetitions for each intercropping system. The intercropping systems consisted of a larger potato plot divided into four sub-plots of 2, 4, 8 and 16 rows of potato (variety Canchan) (0.90 m wide and 10 m long) as host plant of L. huidobrensis separated by 2 rows of conservation strips. The conservation strips consisted either of maize as host of Liriomyza graminivora or the weed Galinsoga parviflora as host of Liriomyza sabaziae. Conservation strips were established one week after potato planting. Standard cultural practices for fertilization, watering and disease control were applied but without insecticide applications.
"

	issues <- "
	Dictionary labels FD1-FD7 as \"Accumulated foliar damage\", but they are weekly % parasitism (FD*INF/100 exact integers); stored as parasitism_percent.
	Simple-landscape rows (Landscape S, rows 50-102): summary means shifted vs INF/FD on 37/54 rows; some S/P-G means divide by 6 not 7. Kept as recorded.
	Sub-plot sampling rows lack an explicit row ID; numbered sequentially in observation.
	"

	notes <- "
	Missing: yield, yield_moisture, yield_part, N_fertilizer, P_fertilizer, K_fertilizer
	Field experiment in San Juan de Ihuanco (complex) and San Vicente de Cañete (simple), Cañete, Peru, winter 2007.
	Potato cv. Canchan; 2/4/8/16-row subplots separated by 2-row maize or Galinsoga conservation strips; no insecticides.
	Weekly INF1-INF7 (larval counts) and FD1-FD7 (% parasitism) in long with order = 1..7 and timing = \"week 1\"..\"week 7\".
	Co-produced by CIP and ICIPE (Mujica 2016, ISBN 978-3-8236-1727-3).
	Not processed: subchapter 2.2 dataset: total mean (equals mean flies + mean parasitoids + mean pupae)
	"

	uri <- "doi:10.21223/P3/1BVYDY"
	group <- "pest_disease"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "CIP",
		publication = "isbn:978-3-8236-1727-3",
		project = "Tackling Liriomyza leafmining flies: invasive pests of global proportions",
		design = NA,
		data_type = "experiment",
		treatment_vars = "landscape;conservation_strip;potato_rows",
		response_vars = "pest_incidence;parasitism_percent;flies_mean;parasitoids_mean;pupae_mean;parasitism_overall",
		carob_contributor = NA,
		carob_LLM = "Gemini 4 Neon",
		carob_date = "202?-??-??",
		carob_completion = 90,
		carob_effort = 0
	)

	f1 <- ff[basename(ff) == "subchapter 2.2 _cropping system dataset.xls"]
	r1 <- carobiner::read.excel(f1, sheet="Cropping system dataserver")

	rows_map <- c("1"=2L, "2"=4L, "3"=8L, "4"=16L)
	land_map <- c("C"="complex", "S"="simple")
	strip_map <- c("P-G"="Galinsoga parviflora", "P-M"="maize")

	# Locality coordinates in Cañete Province (not Dataverse bounding-box corners)
	geo <- data.frame(
		Landscape = c("C", "S"),
		location = c("San Juan de Ihuanco", "San Vicente de Cañete"),
		longitude = c(-76.4792, -76.3853),
		latitude = c(-13.0250, -13.0756),
		geo_uncertainty = c(5000, 5000),
		geo_source = "locality lookup (Cañete Province, Peru)"
	)
	gidx <- match(as.character(r1$Landscape), geo$Landscape)
	stopifnot(!anyNA(gidx))

	sys <- as.character(r1[["Cropping system"]])
	potato_rows <- unname(rows_map[as.character(r1$Plot)])
	key <- paste(r1$Landscape, sys, r1$Plot, r1$Repetition, sep="|")
	obs <- as.integer(ave(seq_len(nrow(r1)), key, FUN=seq_along))

	d <- data.frame(
		country = "Peru",
		adm1 = "Lima",
		adm2 = "Cañete",
		location = geo$location[gidx],
		longitude = geo$longitude[gidx],
		latitude = geo$latitude[gidx],
		geo_uncertainty = geo$geo_uncertainty[gidx],
		geo_source = geo$geo_source[gidx],
		geo_from_source = FALSE,
		trial_id = paste(geo$location[gidx], "2007", sep="_"),
		crop = "potato",
		variety = "Canchan",
		treatment = paste(unname(land_map[as.character(r1$Landscape)]), sys, potato_rows, sep="_"),
		landscape = unname(land_map[as.character(r1$Landscape)]),
		conservation_strip = unname(strip_map[sys]),
		potato_rows = potato_rows,
		intercropped = sys == "P-M",
		intercrops = ifelse(sys == "P-M", "maize", NA_character_),
		intercrop_type = ifelse(sys == "P-M", "strip", NA_character_),
		row_spacing = 90,
		plot_length = 10,
		plot_width = potato_rows * 0.9,
		plot_area = potato_rows * 0.9 * 10,
		rep = as.integer(r1$Repetition),
		observation = obs,
		plot_id = paste(r1$Landscape, sys, r1$Plot, r1$Repetition, obs, sep="_"),
		# Winter cropping season June to November 2007 (exact days not reported)
		planting_date = "2007-06",
		harvest_date = "2007-11",
		insecticide_used = FALSE,
		# Abstract: standard cultural practices included watering
		irrigated = TRUE,
		pest_species = "Liriomyza huidobrensis",
		stress = "pests",
		flies_mean = as.numeric(r1[["mean flies"]]),
		parasitoids_mean = as.numeric(r1[["mean parasitoids"]]),
		pupae_mean = as.numeric(r1[["mean pupae"]]),
		parasitism_overall = as.numeric(r1[["%Parasitism"]]),
		on_farm = FALSE,
		is_survey = FALSE,
		record_id = seq_len(nrow(r1))
	)

	# INF1-INF7: weekly leafminer larval infestation counts; FD1-FD7: weekly % parasitism
	dlong <- do.call(rbind, lapply(1:7, function(w) {
		data.frame(
			record_id = d$record_id,
			order = as.integer(w),
			timing = paste("week", w),
			pest_incidence = as.integer(r1[[paste0("INF", w)]]),
			parasitism_percent = as.numeric(r1[[paste0("FD", w)]])
		)
	}))
	rownames(dlong) <- NULL

	carobiner::write_files(path, meta, d, long=dlong, issues = issues, notes = notes)
}
