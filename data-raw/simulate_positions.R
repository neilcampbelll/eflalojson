# Simulates vessel positions for the small-scale dummy data, which has no real positions.
#
# Writes data-raw/eflalo_dummy/eflalo3_dummy_position.csv, which make_data.R then reads like
# the other CSV files. Run from the package folder, then re-run make_data.R:
#   source("data-raw/simulate_positions.R"); source("data-raw/make_data.R")
#
# For each trip the vessel steams (7 knots) from its departure harbour to near each log event's
# position, fishes for a few hours along a zig-zag line that ends at the log event's recorded
# end position (LE_ELAT, LE_ELON), then steams to its landing harbour. Positions are every
# 10 minutes. Straight steaming legs can clip the coast: this is dummy data, not real tracks.
#
# To show every match level and validation state, the simulated data also includes:
# * fishing positions linked to their log event (FT_REF + LE_ID), SI_STATE "fishing";
# * steaming positions linked only to their trip (FT_REF), SI_STATE "steaming";
# * one trip (TRIP012) not yet validated (SI_STATE empty);
# * two short outings with no logbook trip, linked only to the vessel (VE_REF), not validated.

set.seed(20261203)

# Harbour positions (decimal degrees). From UN/LOCODE where it gives coordinates; Aviles, Motril
# and Vigo are listed without coordinates, so their port positions are used. ESSNI is not a
# UN/LOCODE; it is taken here to be Sanxenxo (Rias Baixas), near those trips' fishing grounds.
harbours <- data.frame(
  code = c("ESAVS", "ESBDF", "ESLLC", "ESMAI", "ESMOT", "ESPNL", "ESRQM", "ESSNI", "ESVGO", "ESZEA", "ESZJY"),
  lat  = c(43.583, 36.183, 42.367, 43.317, 36.717, 40.350, 36.767, 42.400, 42.240, 36.267, 37.167),
  lon  = c(-5.933, -5.917, 3.167, -8.800, -3.517, 0.400, -2.600, -8.810, -8.720, -6.083, -6.950)
)

dir <- "data-raw/eflalo_dummy"
rd <- function(f) utils::read.csv(file.path(dir, f), colClasses = "character", na.strings = "")
trips <- rd("eflalo3_dummy_trip.csv")
log_events <- rd("eflalo3_dummy_log_event.csv")

ping <- 10 * 60                       # seconds between positions
knots <- function(km, secs) km / 1.852 / (secs / 3600)
to_time <- function(d, t) as.POSIXct(paste(d, t), format = "%d/%m/%Y %H:%M", tz = "UTC")

dist_km <- function(lat1, lon1, lat2, lon2) {
  rad <- pi / 180
  a <- sin((lat2 - lat1) * rad / 2)^2 + cos(lat1 * rad) * cos(lat2 * rad) * sin((lon2 - lon1) * rad / 2)^2
  6371 * 2 * asin(sqrt(pmin(1, a)))
}
bearing <- function(lat1, lon1, lat2, lon2) {
  rad <- pi / 180
  y <- sin((lon2 - lon1) * rad) * cos(lat2 * rad)
  x <- cos(lat1 * rad) * sin(lat2 * rad) - sin(lat1 * rad) * cos(lat2 * rad) * cos((lon2 - lon1) * rad)
  (atan2(y, x) / rad) %% 360
}
offset <- function(lat, lon, km, deg) {          # move km along bearing deg (small distances)
  c(lat = lat + km * cos(deg * pi / 180) / 111.32,
    lon = lon + km * sin(deg * pi / 180) / (111.32 * cos(lat * pi / 180)))
}

# Pings along a straight leg from a to b, between times t_start and t_end.
leg <- function(a, b, t_start, t_end) {
  times <- unique(c(seq(t_start, t_end, by = ping), t_end))   # always end exactly at t_end
  f <- secs_between(t_start, times) / max(1, secs_between(t_start, t_end))
  data.frame(time = times, lat = a[["lat"]] + f * (b[["lat"]] - a[["lat"]]),
             lon = a[["lon"]] + f * (b[["lon"]] - a[["lon"]]))
}

# Pings along a zig-zag fishing line from s to e.
fishing_line <- function(s, e, t_start, t_end) {
  p <- leg(s, e, t_start, t_end)
  f <- seq(0, 1, length.out = nrow(p))
  perp <- (bearing(s[["lat"]], s[["lon"]], e[["lat"]], e[["lon"]]) + 90) %% 360
  wiggle <- 0.4 * sin(f * 6 * pi) + stats::rnorm(nrow(p), 0, 0.05)   # km either side of the line
  wiggle[c(1, nrow(p))] <- 0                                          # ends exactly at s and e
  moved <- t(mapply(function(la, lo, w) offset(la, lo, w, perp), p$lat, p$lon, wiggle))
  p$lat <- moved[, "lat"]
  p$lon <- moved[, "lon"]
  p
}

secs_between <- function(from, to) as.numeric(difftime(to, from, units = "secs"))
steam_secs <- function(a, b) dist_km(a[["lat"]], a[["lon"]], b[["lat"]], b[["lon"]]) / (7 * 1.852) * 3600
harbour <- function(code) unlist(harbours[harbours$code == code, c("lat", "lon")])

simulate_trip <- function(trip) {
  t0 <- to_time(trip$FT_DDAT, trip$FT_DTIME)
  t1 <- to_time(trip$FT_LDAT, trip$FT_LTIME)
  events <- log_events[log_events$FT_REF == trip$FT_REF, ]
  events <- events[order(events$LE_ID), ]
  home <- harbour(trip$FT_LHAR)
  pos <- harbour(trip$FT_DHAR)
  t <- t0
  out <- list()

  for (i in seq_len(nrow(events))) {
    e <- c(lat = as.numeric(events$LE_ELAT[i]), lon = as.numeric(events$LE_ELON[i]))
    s <- offset(e[["lat"]], e[["lon"]], stats::runif(1, 2, 4), stats::runif(1, 0, 360))
    arrive <- t + steam_secs(pos, s)
    day_start <- as.POSIXct(paste(as.Date(to_time(events$LE_CDAT[i], "00:00")), "05:00"), tz = "UTC")
    fish_start <- max(arrive, day_start)
    last <- i == nrow(events)
    latest_end <- t1 - steam_secs(e, home)                 # must leave by then to land on time
    fish_end <- if (last) min(fish_start + 5 * 3600, latest_end) else fish_start + 4 * 3600
    if (secs_between(fish_start, fish_end) < 3600) {        # little time: fish one hour, as late as possible
      fish_end <- max(latest_end, arrive + 3600)              # (if even that is too late, steam back faster)
      fish_start <- max(arrive, fish_end - 3600)
    }
    out[[length(out) + 1]] <- cbind(leg(pos, s, t, arrive), state = "steaming", LE_ID = NA)
    out[[length(out) + 1]] <- cbind(fishing_line(s, e, fish_start, fish_end), state = "fishing",
                                    LE_ID = events$LE_ID[i])
    pos <- e
    t <- fish_end
  }
  back_start <- max(t, t1 - steam_secs(pos, home))
  out[[length(out) + 1]] <- cbind(leg(pos, home, back_start, t1), state = "steaming", LE_ID = NA)

  p <- do.call(rbind, out)
  p$time <- as.POSIXct(round(as.numeric(p$time) / 60) * 60, origin = "1970-01-01", tz = "UTC")
  p <- p[!duplicated(p$time) & p$time >= t0 & p$time <= t1, ]
  p$VE_REF <- trip$VE_REF
  p$FT_REF <- trip$FT_REF
  p
}

# A short outing with no logbook trip: out from the home harbour and back, not validated.
simulate_outing <- function(ve_ref, harbour_code, start) {
  h <- harbour(harbour_code)
  far <- offset(h[["lat"]], h[["lon"]], 6, stats::runif(1, 0, 360))
  t_out <- start + steam_secs(h, far)
  p <- rbind(leg(h, far, start, t_out), leg(far, h, t_out + ping, t_out + ping + steam_secs(far, h)))
  p$time <- as.POSIXct(round(as.numeric(p$time) / 60) * 60, origin = "1970-01-01", tz = "UTC")
  p <- p[!duplicated(p$time), ]
  cbind(p, state = NA, LE_ID = NA, VE_REF = ve_ref, FT_REF = NA)
}

positions <- do.call(rbind, c(
  lapply(seq_len(nrow(trips)), function(i) simulate_trip(trips[i, ])),
  list(simulate_outing("VES001", "ESAVS", as.POSIXct("2000-06-12 06:00", tz = "UTC")),
       simulate_outing("VES004", "ESLLC", as.POSIXct("2000-11-09 07:00", tz = "UTC")))
))

# TRIP012 is left unvalidated, to show positions with no SI_STATE yet.
positions$state[positions$FT_REF %in% "TRIP012"] <- NA

# Speed and heading from each position to the next one of the same vessel.
positions <- positions[order(positions$VE_REF, positions$time), ]
n <- nrow(positions)
nxt <- c(2:n, n)
same <- positions$VE_REF == positions$VE_REF[nxt] & seq_len(n) != nxt
km <- dist_km(positions$lat, positions$lon, positions$lat[nxt], positions$lon[nxt])
secs <- as.numeric(positions$time[nxt] - positions$time, units = "secs")
positions$SI_SP <- ifelse(same & secs > 0, round(knots(km, secs), 1), 0)
positions$SI_HE <- ifelse(same, round(bearing(positions$lat, positions$lon,
                                              positions$lat[nxt], positions$lon[nxt])), 0)

out <- data.frame(
  VE_REF = positions$VE_REF, FT_REF = positions$FT_REF, LE_ID = positions$LE_ID,
  SI_LATI = round(positions$lat, 5), SI_LONG = round(positions$lon, 5),
  SI_DATE = format(positions$time, "%d/%m/%Y"), SI_TIME = format(positions$time, "%H:%M"),
  SI_SP = positions$SI_SP, SI_HE = positions$SI_HE, SI_STATE = positions$state
)
utils::write.csv(out, file.path(dir, "eflalo3_dummy_position.csv"), row.names = FALSE, na = "")
message(nrow(out), " positions written")
