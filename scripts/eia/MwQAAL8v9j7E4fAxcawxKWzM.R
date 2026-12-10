# R script for "carob"
# license: GPL (>=3)

## DRAFT written by an AI assistant (Claude Sonnet 5.5) from the raw xlsx only.
## Not run with carobiner::write_files(): the dataset URI is unknown and the 
## terminag vocabulary could not be loaded where this was written.
## Rename this file (doi_..._.R) and move it to scripts/_draft/pest_disease/ once the uri is known.

## ISSUES
# 1. uri/DOI, title and abstract unknown (placeholders below). data_organization (CIP), project (EiA)
#    and the partner (One-Acre Fund, "to be confirmed" in the data) come from the form fields.
# 2. HALF OF THE DATA IS NOT PROCESSED: 917 of the 1989 submissions (June - September 2023, 
#    2786 of the 5798 plot records) have no household identifier, no county and no coordinates, 
#    and cannot be located or linked to a household or plot (they include 204 of the 364 
#    harvest records). They look like an earlier (Long Rains 2023) cohort. The authors should
#    be contacted (see AGENTS.md section 12). Only the 57 households of the Short Rains 2023 
#    cohort (Oct 2023 - Mar 2024; sample_size = 57 in the form) are processed.
# 3. The plot number and barcode (treatment_ID) recorded with each record are inconsistent
#    (the same barcode appears for several plots and for two households). Plots are
#    therefore identified by the label plot_detail ("<variety> Variety, <treatment>"). In 7 households
#    14 records with a third variety label are not used, and 10 records without a label are not used.
# 4. The variety is the most frequent deployed_variety of the plot. It differs from the variety in the 
#    plot label for 282 of 2901 records (mostly labelled Nyota or Unica but deployed Wanjiku), 
#    and in 25 plots deployed_variety is not constant. The treatment is taken from the label, 
#    which differs from treatment_name in 1.7% of the records.
# 5. Coordinates are recorded at each visit: the median per household is used. They vary by more than 
#    500 m (up to 5 km) in 7 households. The altitude (2-22 m) is not credible and is not used.
# 6. Late blight severity (LB_score, 0-97): the scale is not documented (assumed percentage). 
#    There are 22 duplicated plot-date records (16 with different scores): the last one is kept.
# 7. Yield: tuberweightper_ha (t/ha, fresh tubers) x 1000. 158 of the 228 plots have a harvest
#    (2 harvest records are among the records not used). Yields range from 2 to 50 t/ha.
# 8. The date of a fungicide application is the date of the visit (no application date in the form). 
#    fungicide_times counts the distinct dates with an application recorded; it is NA for the 
#    7 plots with no spray visit. Some Farmer Practice sprays ("other_systemic") have no 
#    active ingredient.
# 9. fungicide_strategy_ (DST vs farmer practice) is the treatment; the number of sprays is a 
#    result of the strategy and not a treatment variable.
# 10. Previous crop was a multiple choice: values are joined with ";" and some free texts were 
#     corrected ("Nappies grass" read as napier grass).
# 11. plant_density is computed from the number of plants (40) in the plot (10.8 m2): 37037 plants/ha;
#     the planned spacing (75 x 30 cm) would give 44444. All households have the same values.

## NEW
# fungicide_strategy_; land_prep_method: "furrows"; fungicide_product: "propineb" 
# (not in values_fungicides)

## MISSING
# Fertilizer: 147 records say fertilizer was applied but no product or quantity is recorded.

## NOT PROCESSED
# sheet plotnC (first contact fungicide applications, 184 records), DST recommendation, decision, 
# rainy days and spray disk; fungicide dose, volume, costs and EIQ; labour and input costs; 
# germination count, emergence and gapping; weeding; tuber number and size classes; 
# marketable yield (per acre, unit not clear); farmer evaluation; the site selection survey (knowledge 
# and practices of the farmer, host crops, calamities); tillage and harrowing; trial ratings 
# (drought, hail, ...); other pests and diseases.

carob_script <- function(path) {

"On-farm validation of the potato Late Blight Decision Support Tool (DST) in Kenya (CIP, EiA use case). 
Replace this text with the title and abstract of the repository."

	uri <- "MwQAAL8v9j7E4fAxcawxKWzM"
	group <- "eia"
	ff <- carobiner::get_data(uri, path, group)

	meta <- carobiner::get_metadata(uri, path, group, major=1, minor=0,
		data_organization = "CIP",
		publication = NA,
		project = "EiA",
		data_type = "on-farm experiment",
		treatment_vars = "fungicide_strategy_;variety",
		response_vars = "yield;disease_severity",
		carob_completion = 70,
		carob_effort = 0,
		carob_contributor = "Cedric Ngakou", 
		usecase_name = 'Late blight kenya CIP',
		carob_LLM = "Claude Sonnet 5.5",
		carob_date = "2026-11-29",
		notes = "Short Rains 2023 only (households with an identifier). yield is the fresh weight of tubers",
		design = NA
	)

	f <- ff[basename(ff) == "EiA_Late_Blight_Validation_raw_2023.xlsx"]
	f <- "~/Carob doc/EiA_Late Blight_Validation_raw_2023.xlsx"
	r1 <- carobiner::read.excel(f, sheet="data", col_types="text")
	r2 <- carobiner::read.excel(f, sheet="plotn", col_types="text")
	# the first row of each sheet has the question labels
	r1 <- r1[-1, ]
	r2 <- r2[-1, ]

	xl_date <- function(x) as.Date(as.numeric(x), origin="1899-12-30")
	last_valid <- function(x, id) {
		sapply(split(x, id), function(i) {
			i <- i[!is.na(i)]
			if (length(i) > 0) i[length(i)] else NA_character_
		})
	}
	modal <- function(x) {
		x <- x[!is.na(x)]
		if (length(x) == 0) NA_character_ else names(sort(table(x), decreasing=TRUE))[1]
	}

## Only the submissions with a household identifier (Oct 2023 - Mar 2024, Short Rains 2023)
## have a location. The others (Jun - Sep 2023) cannot be located and are not processed.
	r1 <- r1[!is.na(r1$hh_ID), ]
	i <- match(r2[["_parent_index"]], r1[["_index"]])
	r2 <- r2[!is.na(i), ]
	i <- i[!is.na(i)]
	r2$hhid <- r1$hh_ID[i]
	r2$event <- r1[["event_data/event"]][i]
	r2$day <- xl_date(r1$today[i])

## household level (one value per household). Coordinates are recorded at each visit: median
	hh <- sort(unique(r1$hh_ID))
	hv <- function(x) last_valid(r1[[x]], r1$hh_ID)[hh]
	cmed <- function(x) tapply(as.numeric(r1[[x]]), r1$hh_ID, median, na.rm=TRUE)[hh]
	h <- data.frame(
		hhid = hh,
		adm1 = hv("EA_county"),
		adm2 = hv("EA_subcounty"),
		adm3 = hv("EA_ward"),
		latitude = as.numeric(cmed("landmark/eia_addon_latitude")),
		longitude = as.numeric(cmed("landmark/eia_addon_longitude")),
		planting_date = as.character(xl_date(hv("planting/plantingDate"))),
		row_spacing = as.numeric(hv("planting/btwnrow")),
		plant_spacing = as.numeric(hv("planting/withinRow")),
		plot_area = as.numeric(hv("planting/aream")),
		plants = as.numeric(hv("planting/plantpopulation")),
		irrigated = hv("site_selection/plot_history/prdsystem/irrigwater") == "yes",
		prev = hv("site_selection/plot_history/crophistory/prevCrop_immediate"),
		prev_other = hv("site_selection/plot_history/crophistory/otherPrevCrop_immediate_other"),
		soil = hv("site_selection/plot_history/soil_type/soiltype"),
		prep = hv("planting/land_preparation"),
		row.names = NULL
	)

## plot level. The plots (2 varieties x 2 treatments in each household) are identified by the 
## label "<variety> Variety, <treatment>" (plot_detail): the plot number and the barcodes are 
## inconsistent. Records without a label, and records with a third variety label in a household 
## (entry errors) are not used.
	r2$lab <- r2[["plotn/plot_detail"]]
	r2 <- r2[!is.na(r2$lab), ]
	r2$lv <- sub(" Variety, .*", "", r2$lab)
	vc <- table(r2$hhid, r2$lv)
	keep <- apply(vc, 1, function(i) names(sort(i, decreasing=TRUE))[1:2])
	r2 <- r2[mapply(function(h, v) v %in% keep[, h], r2$hhid, r2$lv), ]
	pk <- paste(r2$hhid, r2$lab, sep="|")
	keys <- sort(unique(pk))
	pl <- data.frame(
		key = keys,
		hhid = sub("\\|.*", "", keys),
		label = sub(".*\\|", "", keys),
		row.names = NULL
	)
	pl$label_variety <- sub(" Variety, .*", "", pl$label)
	pl$treatment <- ifelse(grepl("DST", pl$label), "DST", "Farmer Practice")
	pl$dep_variety <- as.character(sapply(split(r2[["plotn/deployed_variety"]], pk)[keys], modal))
	pl$plot_id <- paste0(pl$hhid, "-", pl$label_variety, "-", ifelse(pl$treatment == "DST", "DST", "FP"))

## harvest (tonnes/ha, fresh tubers)
	ph <- "plotn/harvest/tubernumber/tuber_weight/tuberweightper_ha"
	harv <- as.character(sapply(split(r2[[ph]], pk)[keys], function(i) { i <- i[!is.na(i)]; if (length(i) > 0) i[length(i)] else NA }))
	hdate <- as.character(sapply(split(as.character(ifelse(!is.na(r2[[ph]]), as.character(r2$day), NA)), pk)[keys], function(i) { i <- i[!is.na(i)]; if (length(i) > 0) i[length(i)] else NA }))

## fungicide applications: the date of the application is the date of the visit
	aa <- ifelse(r2$event == "event6" & !is.na(r2[["plotn/trt2_fung_app/active_agent"]]), r2[["plotn/trt2_fung_app/active_agent"]], r2[["plotn/Farmer_Practice/trt1_fung_app/active_agent"]])
	prod <- ifelse(r2$event == "event6" & !is.na(r2[["plotn/trt2_fung_app/fungicide"]]), r2[["plotn/trt2_fung_app/fungicide"]], r2[["plotn/Farmer_Practice/trt1_fung_app/trt1_fungicides"]])
	sprayed <- r2$event == "event6" & !is.na(prod)
	ai <- function(x) {
		sapply(strsplit(x, "_\\+_"), function(i) paste(unique(tolower(gsub("_", " ", sub("_?[0-9].*$", "", i)))), collapse=";"))
	}
	spr <- data.frame(key=pk[sprayed], date=as.character(r2$day[sprayed]), 
		fungicide_product=ifelse(is.na(aa[sprayed]), NA, ai(aa[sprayed])), stringsAsFactors=FALSE)
	spr <- unique(spr)
	# several products on the same day: one record
	spr <- do.call(rbind, lapply(split(spr, paste(spr$key, spr$date)), function(i) {
		p <- unique(unlist(strsplit(i$fungicide_product[!is.na(i$fungicide_product)], ";")))
		data.frame(key=i$key[1], date=i$date[1], fungicide_product=if (length(p) > 0) paste(p, collapse=";") else NA_character_, stringsAsFactors=FALSE)
	}))
	monitored <- unique(pk[r2$event == "event6"])
	times <- as.integer(table(factor(spr$key, levels=keys)))
	times[!(keys %in% monitored)] <- NA

	m <- match(pl$hhid, h$hhid)
## previous crop: several crops can be selected (separated by spaces); "other" has a free text
	prev_crop <- function(x, other) {
		fix <- c(oat="oats", peas="pea", carrots="carrot", chickpeas="chickpea", potatoIrish="potato", beans="common bean", "nappies grass"="napier grass")
		sapply(seq_along(x), function(i) {
			if (is.na(x[i])) return(NA_character_)
			p <- strsplit(x[i], " ")[[1]]
			p[p == "other"] <- tolower(trimws(other[i]))
			p <- p[!is.na(p)]
			p <- ifelse(p %in% names(fix), fix[p], p)
			paste(p, collapse=";")
		})
	}
	prev <- prev_crop(h$prev[m], h$prev_other[m])

	d <- data.frame(
		country = "Kenya",
		adm1 = carobiner::fix_name(h$adm1[m], "title"),
		adm2 = carobiner::fix_name(h$adm2[m], "title"),
		adm3 = carobiner::fix_name(h$adm3[m], "title"),
		latitude = h$latitude[m],
		longitude = h$longitude[m],
		hhid = pl$hhid,
		plot_id = pl$plot_id,
		treatment = pl$treatment,
		fungicide_strategy_ = pl$treatment,
		crop = "potato",
		variety = ifelse(is.na(pl$dep_variety), pl$label_variety, pl$dep_variety),
		previous_crop = prev,
		planting_date = h$planting_date[m],
		harvest_date = hdate,
		row_spacing = h$row_spacing[m],
		plant_spacing = h$plant_spacing[m],
		plot_area = h$plot_area[m],
		plant_density = h$plants[m] * 10000 / h$plot_area[m],
		irrigated = h$irrigated[m],
		land_prep_method = h$prep[m],
		soil_type = h$soil[m],
		fungicide_times = times,
		fungicide_used = times > 0,
		yield = as.numeric(harv) * 1000,
		stringsAsFactors = FALSE
	)
	d$record_id <- d$plot_id
	d$trial_id <- d$hhid
	d$season <- "short rains"
	d$stress <- "disease"
	d$on_farm <- TRUE
	d$is_survey <- FALSE
	d$geo_from_source <- TRUE
	d$yield_part <- "tubers"
	d$yield_isfresh <- TRUE

## repeated observations: late blight severity scores and fungicide applications
	sd <- xl_date(r2[["plotn/LB_severity/date_severity"]])
	sc <- r2[["plotn/LB_severity/LB_score"]]
	ok <- !is.na(sd) & !is.na(sc)
	sev <- data.frame(key=pk[ok], date=as.character(sd[ok]), disease_severity=sc[ok], stringsAsFactors=FALSE)
	sev <- sev[!duplicated(sev[, c("key", "date")], fromLast=TRUE), ]
	sev$disease <- "potato late blight"
	spr$disease_severity <- NA
	spr$disease <- NA
	sev$fungicide_product <- NA
	dlong <- rbind(sev[, c("key", "date", "disease", "disease_severity", "fungicide_product")], 
				   spr[, c("key", "date", "disease", "disease_severity", "fungicide_product")])
	dlong$fungicide_used <- ifelse(is.na(dlong$disease), TRUE, NA)
	dlong$record_id <- pl$plot_id[match(dlong$key, pl$key)]
	dlong$key <- NULL
	dlong <- dlong[order(dlong$record_id, dlong$date), c("record_id", "date", "disease", "disease_severity", "fungicide_product", "fungicide_used")]
	rownames(dlong) <- NULL
    d$usecase_names = "Late Blight Kenya CIP"
 
	carobiner::write_files(path, meta, d, long=dlong)
}
