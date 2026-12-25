# R script for "carob"
# license: GPL (>=3)

## REJECTED
# There is no yield, and it cannot be computed: the length of the ridges that were harvested is not given.
# What is left is some management of 511 maize plots, without planting dates, fertilizer or variety.

carob_script <- function(path) {

"Malawi: Yield Cuts Survey

This study contains data from a survey about yield cuts in Malawi.

The Malawi project has local theme 'Agro-ecological intensification in Malawi through action research with smallholder farmers' with a lot of emphasis on co-learning with farmers and other stakeholders. The purpose of the Africa RISING Malawi component is to enhance farmer knowledge and support sustainable intensification (SI) pathways for productivity gains in maize-legume diversified systems, that also integrates livestock-related enterprises such as improved fodder for intensified dairy production. The project is setting up a research approach that systematically assesses SI best-bet options that appropriately respond to the needs of resource-poor farmers - particularly female headed households. Building on successful examples of participatory action research and experiences from biophysical research on smallholder farms in Malawi over the past 2 decades, the research team has begun taping into these products of agricultural research to move towards more sustainable smallholder production systems. We envisage that farm-scale production strategies employed by different farm/farmer typologies will be further distilled through scenario analyses using farming systems simulation modeling approaches. The project works with an alliance of actors, (agro-dealers, extension services, NGOs, local government structures, etc) as R4D platforms for the two districts."

issues <- "
	Yield cannot be computed. The length of the ridges that were harvested is not given.
	The codes for the legumes, other crops and types of maize (1 to 4) are not explained in the file.
	It is not explained what the 'high' and 'low' plot of a household are (probably the soil fertility).
"

notes <- "
	One record for each maize plot (a 'high' and a 'low' plot for each household), May 2015.
	Days and months were swapped in many dates (e.g. 5 December is 12 May); this was corrected.
	One date that is not in May was set to NA.
	Two longitudes of 0.34 and 14 degrees were corrected to 34 degrees.
	Household codes that were used twice on a sheet were not merged with the other sheets.
	Plots without maize were removed, because the code of their crop is not known.
	ears_plant is the number of cobs divided by the number of plants, for the three locations in the plot.
	row_spacing is the mean distance between ridges at three locations. A value of 95 was corrected to 0.95 m; values below 0.5 m were set to NA.
	striga_infected is TRUE if witchweed was seen on a ridge or in a furrow.
	The names of the fields were not used because these can be names of people.
	NOT PROCESSED: weights of cobs, pods, stover and weeds (no area), grain moisture meter readings, legume plants and pods.
	NOT PROCESSED: codes for slope and rented plots, weed ratings, herbicides in the previous year, hours of weeding.
	MISSING: harvested area, codebook, planting date, fertilizer, variety.
"

	uri <- "doi:10.7910/DVN/R4U8CZ"
	group <- "survey"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=2, minor=0,
		data_organization = "LUANAR;MSU;IFPRI;MMOA",
		publication = NA,
		project = "Africa RISING",
		design = NA,
		data_type = "survey",
		treatment_vars = "none",
		response_vars = "none",
		carob_contributor = NA,
		carob_date = "2026-10-29",
		carob_LLM = "Claude Opus 5.6",
		carob_completion = 60
	)

	f <- ff[basename(ff) == "yieldcutsdata.xlsx"]
	sheets <- c("PART A", "PART B", "PART C", "PART D", "PART H", "PART I", "PART J", "PART K", "PART P")
	# the headers are in the first rows; the variables get the names v1, v2, ...
	r <- lapply(sheets, function(s) {
		x <- as.data.frame(carobiner::read.excel(f, sheet=s, col_names=FALSE, col_types="text", na=c("", ".", "NA")))
		names(x) <- paste0("v", 1:ncol(x))
		x <- x[grepl("^[0-9]{4}$", x$v1), ]
		x[!(x$v1 %in% x$v1[duplicated(x$v1)]), ]
	})
	names(r) <- sheets

	## date
	x <- r[["PART A"]]$v2
	x <- gsub("/215$|/20015$", "/2015", x)
	dmy <- grepl("/", x)
	date <- rep(as.Date(NA), length(x))
	date[dmy] <- as.Date(x[dmy], "%d/%m/%Y")
	date[!dmy] <- as.Date(as.integer(x[!dmy]), origin="1899-12-30")
	month <- format(date, "%m")
	day <- format(date, "%d")
	# month and day were swapped
	i <- which(month != "05" & day == "05")
	day[i] <- month[i]
	month[i] <- "05"
	dates <- data.frame(hhid=r[["PART A"]]$v1, harvest_date=ifelse(month == "05", paste0("2015-05-", day), NA))

	## the high and the low plot have the same questions
	field <- rbind(data.frame(plot_id="high", r[["PART B"]]), data.frame(plot_id="low", r[["PART I"]]))
	crops <- rbind(data.frame(plot_id="high", r[["PART C"]]), data.frame(plot_id="low", r[["PART J"]]))
	maize <- rbind(data.frame(plot_id="high", r[["PART D"]]), data.frame(plot_id="low", r[["PART K"]]))
	weeds <- rbind(data.frame(plot_id="high", r[["PART H"]]), data.frame(plot_id="low", r[["PART P"]]))

	field$v8[which(field$v8 %in% c("0.34", "14"))] <- "34"
	product <- tolower(field$v14)
	roundup <- grepl("round", product)
	harness <- grepl("har|hannes", product)
	cypermethrin <- grepl("cyperm", product)

	d1 <- data.frame(
		hhid = field$v1,
		plot_id = field$plot_id,
		latitude = -(as.numeric(field$v4) + as.numeric(field$v5) / 60 + as.numeric(field$v6) / 3600),
		longitude = as.numeric(field$v8) + as.numeric(field$v9) / 60 + as.numeric(field$v10) / 3600,
		# cypermethrin is an insecticide
		herbicide_used = field$v13 == "1" & !(cypermethrin & !roundup & !harness),
		herbicide_product = ifelse(roundup & harness, "acetochlor;glyphosate", ifelse(roundup, "glyphosate", ifelse(harness, "acetochlor", "unknown"))),
		insecticide_used = ifelse(cypermethrin, TRUE, NA),
		insecticide_product = ifelse(cypermethrin, ifelse(grepl("acet", product), "acetamiprid;cypermethrin", "cypermethrin"), NA),
		weeding_times = as.integer(field$v17)
	)
	d1$herbicide_product[which(!d1$herbicide_used)] <- "none"

	spacing <- sapply(crops[, c("v15", "v16", "v17")], as.numeric)
	spacing[which(spacing == 95)] <- 0.95
	spacing[which(spacing < 0.5)] <- NA
	d2 <- data.frame(hhid=crops$v1, plot_id=crops$plot_id, row_spacing=100 * rowMeans(spacing, na.rm=TRUE))

	# "harvested" or "not yet ready" instead of a number
	maize[sapply(maize, grepl, pattern="harv|ready")] <- NA
	plants <- rowSums(sapply(maize[, c("v5", "v6", "v7")], as.numeric))
	cobs <- rowSums(sapply(maize[, c("v8", "v10", "v12")], as.numeric))
	d3 <- data.frame(
		hhid = maize$v1,
		plot_id = maize$plot_id,
		crop = ifelse(maize$v2 == "1", "maize", NA),
		intercropped = c(TRUE, FALSE)[as.integer(maize$v4)],
		ears_plant = ifelse(plants > 0, cobs / plants, NA)
	)

	d4 <- data.frame(hhid=weeds$v1, plot_id=weeds$plot_id,
		striga_infected = rowSums(sapply(weeds[, c("v2", "v3", "v4", "v13", "v14", "v15")], as.numeric)) > 0)

	d <- merge(d3[!is.na(d3$crop), ], d1, by=c("hhid", "plot_id"), all.x=TRUE)
	d <- merge(d, d2, by=c("hhid", "plot_id"), all.x=TRUE)
	d <- merge(d, d4, by=c("hhid", "plot_id"), all.x=TRUE)
	d <- merge(d, dates, by="hhid", all.x=TRUE)

	d$trial_id <- d$hhid
	d$country <- "Malawi"
	d$geo_from_source <- !is.na(d$latitude)
	d$on_farm <- TRUE
	d$is_survey <- TRUE

	carobiner::write_files(path, meta, d, issues=issues, notes=notes)
}
