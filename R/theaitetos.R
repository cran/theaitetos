# ==========================================================================
# ++ [ T h e  _  A I  _  t e t o s ] : ANCIENT INTELLIGENCE ENGINE
# --------------------------------------------------------------------------
#                     Katharina Maria Brecht (2026)
#                             Core - functions
# >> CORE LAYER: GEOMETRIC PROJECTION, SUPERPOSITION & VISUALIZATION
# ==========================================================================
#
#' @title Generate Dynamic Octahedron Wave Interference Fields (Kata's Ancient Intelligence Engine)
#'
#' @description
#' This core function of the \code{theaitetos} architecture computes the
#' deterministic 3D-to-2D vector projection and scalar wave superposition of a
#' regular octahedron. It serves as a computational bridge across millennia, honoring
#' the mathematical legacy of Theaetetus of Athens (400 BC) by compiling humanity's
#' first documented "Ancient Intelligence" into executable R matrices.
#'
#' @details
#' \bold{The Convergence of the Four Realms:}
#' \itemize{
#'   \item \bold{Philosophy (Plato's Allegory of the Cave):} The projection of the 3D coordinate
#'   system onto a flat 2D boundary plane mathematically simulates the shadow cast by a higher
#'   geometrical archetype onto a lower-dimensional space.
#'   \item \bold{Biology (Protein Dynamics):} Viral capsids self-assemble in perfect octahedral
#'   symmetry based on principles of minimal energy. By modulating the phase parameter (\code{t}),
#'   the pulsation and vibration of these protein shells are simulated. In the biological
#'   "capsid" mode, the wave frequency is precisely regulated via the Golden Ratio.
#'   \item \bold{Mineralogy (Fluorite Crystal Systems):} Under intense thermodynamic pressure,
#'   fluorite crystallizes into flawless octahedrons whose microcosmic lattices follow the
#'   exact same vibrational symmetries as macrocosmic waves.
#'   \item \bold{Quantum Physics (The Holographic Universe):} If the universe is a
#'   holographic system, the entire information of our three-dimensional spacetime exists as a
#'   flat code on a cosmic boundary—precisely how this engine decodes the spacetime matrix on screen.
#' }
#'
#' @param mode Character string. The computation mode: \code{"baseline"}, \code{"fluorite"}, \code{"capsid"}, or \code{"universe"}.
#' @param k Numerical value. The wavenumber defining the spatial frequency. If \code{NULL}, the value is automatically assigned.
#' @param t Numerical value. The time-phase parameter controlling the phase-space rotation. Default is 0.
#' @param rotate Logical. If \code{TRUE}, a dynamic phase-space rotation is applied. Default is \code{TRUE}.
#'
#' @return
#' Returns a \code{data.frame} of the space-time grid containing three columns: \code{X} (horizontal coordinates), \code{Y} (vertical coordinates), and \code{Intensitaet} (computed interference intensity values).
#'
#' @references
#' \itemize{
#'   \item Euclid (ca. 300 BC). \emph{Elements, Book XIII} (Primary stereometric octahedron coordinates). Registered under: \code{urn:cts:greekLit:tlg1799.tlg001}
#'   \item Plato (ca. 369 BC). \emph{Theaetetus} & \emph{Politeia} (Allegory of the Cave). Registered under: \code{urn:cts:greekLit:tlg0059.tlg006}
#'   \item Bragg, W. L. (1914). \emph{The Analysis of Crystals by the X-ray Spectrometer}. \emph{Proceedings of the Royal Society of London. Series A}, 89(613), 430-438. <doi:10.1098/rspa.1914.0015>
#'   \item Caspar, D. L., & Klug, A. (1962). \emph{Physical Principles in the Construction of Regular Viruses}. \emph{Cold Spring Harbor Symposia on Quantitative Biology}, 27, 1-24. <doi:10.1101/SQB.1962.027.001.005>
#' }
#'
#' @examples
#' # Fast executable example for CRAN automated testing
#' # CRAN test footprint protection:
#' # The core engine computes a matrix grid of 40,000 observations.
#' # Using head() validates the structural execution without CPU overhead.
#' grid_data <- generate_dynamic_octahedron(mode = "baseline", t = 0, rotate = FALSE)
#' head(grid_data)
#'
#' @export
generate_dynamic_octahedron <- function(mode = c("baseline", "fluorite", "capsid", "universe"), k = NULL, t = 0, rotate = TRUE) {

  mode <- match.arg(mode)

  phi <- (1 + sqrt(5)) / 2

  if (is.null(k)) {
    k <- switch(mode,
                "baseline"  = 8.0,
                "fluorite"  = 14.0,
                "capsid"    = 3.24 * phi,
                "universe"  = 23.0)
  }

  vertices <- matrix(c(
    1,  0,  0,  -1,  0,  0,
    0,  1,  0,   0, -1,  0,
    0,  0,  1,   0,  0, -1
  ), ncol = 3, byrow = TRUE)

  if(rotate) {
    cos_t <- cos(t * 0.5)
    sin_t <- sin(t * 0.5)
    cx <- vertices[, 1] * cos_t + vertices[, 3] * sin_t
    cy <- vertices[, 2] * cos_t - vertices[, 3] * sin_t
  } else {
    cx <- vertices[, 1] + 0.5 * vertices[, 3]
    cy <- vertices[, 2] + 0.5 * vertices[, 3]
  }

  grid_size <- 200
  raumzeit_grid <- expand.grid(
    X = seq(-2.5, 2.5, length.out = grid_size),
    Y = seq(-2.5, 2.5, length.out = grid_size)
  )

  wellen_feld <- numeric(nrow(raumzeit_grid))
  for(i in 1:length(cx)) {
    r <- sqrt((raumzeit_grid$X - cx[i])^2 + (raumzeit_grid$Y - cy[i])^2)
    welle <- cos(k * r - t) / (sqrt(r) + 0.1)
    wellen_feld <- wellen_feld + welle
  }

  raumzeit_grid$Intensitaet <- wellen_feld^2
  stopifnot(sum(raumzeit_grid$Intensitaet) > 0)
  return(raumzeit_grid)
}

# Empirische Notizen zur Baseline k = 8.0:
# Der Wert 8.0 ist das momentan beste Ergebnis meiner empirischen Feinabstimmung der letzten zwei Monate
#
# 1. Numerische Stabilitaet: Bei 200x200 Gitter perfekte raeumliche Frequenz ohne Aliasing.
# Sie ist gross genug, um die feinen Interferenzmuster und die Kristall-Symmetrien sichtbar
# zu machen, aber gleichzeitig klein genug, um Aliasing-Effekte (visuelle Artefakte oder Pixelfehler im Raster)
# im diskreten Raum zu verhindern.
#
# 2. Physikalische Plausibilitaet: Simuliert realistisches Abklangverhalten:
# Die Wellenzahl k steuert die Dichte der Interferenzringe.
# Bei 8.0 simuliere ich ein realistisches Abklang- und Ueberlagerungsverhalten,
# das den echten physikalischen Symmetrien in der strukturellen Virologie (wie Capsid-Proteinhuellen)
# und der Kristallographie (wie Fluorit-Gitterstrukturen) phaenotypisch nahekommt.
#
# 3. Visuelle Aesthetik: Verhindert strukturlose Farbflaechen oder flimmernde Uebersteuerung.
# Werte weit unterhalb von 5 oder weit oberhalb von 15 fuehren entweder
# zu strukturlosen Farbflaechen oder zu einem uebersteuerten, flimmernden Bild.
# Deshalb ist fuer mich die 8.0 der empirisch ermittelte,
# optimale Baseline-Zustand fuer mein visuelles Quantenhologramm.
#

#' @title Visualization of the Symmetrical Quantum Hologram
#'
#' @description
#' Generates a high-resolution, interpolated raster visualization of the
#' dynamic octahedron interference field utilizing the solar-fluorite crystal palette.
#' This function projects the mathematical intensities of the space-time matrix
#' into a visible, aesthetic quantum hologram.
#'
#' @details
#' \bold{The Visual Aesthetics of Color Layers:} \cr
#' The spectral palette simulates the thermodynamic transition from pure absorption to pure light:
#' \itemize{
#'   \item \code{#020205} (Deep Black): The infinite vacuum of quantum space.
#'   \item \code{#1A0A3A} (Deep Purple) & \code{#8A2BE2} (Glowing Violet): Crystalline resonance steps.
#'   \item \code{#FFA500} (Solar Gold): The energetic baseline state where the dynamic title radiates.
#'   \item \code{#FFFFFF} (Pure Light): Constructive wave interference maxima points.
#' }
#'
#' @param field_data A \code{data.frame} generated by \code{generate_dynamic_octahedron()}.
#' @param title_text Character string. The main title of the plot. Default is \code{"// KATA LOG: Stereometric Capsid Resonance"}.
#'
#' @return Returns a \code{ggplot} object representing the continuous scalar wave field layers under the solar-fluorite color palette.
#'
#'
#' @examples
#' # Fast executable plotting test for CRAN automated builds:
#' tiny_data <- generate_dynamic_octahedron(mode = "baseline", t = 0, rotate = FALSE)
#' test_plot <- plot_quantum_hologram(tiny_data, title_text = "// TEST RUN")
#' # Verify it returns a ggplot object cleanly
#' methods::is(test_plot, "ggplot")
#'
#' @export
#' @importFrom ggplot2 ggplot aes geom_raster scale_fill_gradientn theme_void theme element_rect element_text margin labs coord_fixed element_blank
#'
plot_quantum_hologram <- function(field_data, title_text = "// KATA LOG: Stereometric Capsid Resonance") {

  X <- Y <- Intensitaet <- NULL


  ggplot2::ggplot(field_data, ggplot2::aes(x = X, y = Y, fill = Intensitaet)) +
    ggplot2::geom_raster(interpolate = TRUE) +
    ggplot2::scale_fill_gradientn(colors = c("#020205", "#1A0A3A", "#8A2BE2", "#FFA500", "#FFFFFF")) +
    ggplot2::coord_fixed(ratio = 1) +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = "#020205", color = NA),
      panel.background = ggplot2::element_rect(fill = "#020205", color = NA),
      plot.title = ggplot2::element_text(color = "#FFA500", family = "mono", size = 12, face = "bold"),
      plot.subtitle = ggplot2::element_text(color = "#8F9BB3", family = "mono", size = 8),
      panel.grid = ggplot2::element_blank(),
      legend.position = "none",
      plot.margin = ggplot2::margin(20, 20, 20, 20)
    ) +
    ggplot2::labs(
      title = title_text,
      subtitle = "Core Developer: TheAItetos & Katharina Maria Brecht"
    )
}
# ==========================================================================
# >> HISTORICAL FOUNDATION LAYER: EUCLIDEAN STEREOMETRY UNITS
# ==========================================================================

#' @title Get Classical Euclidean Stereometry Constants
#'
#' @description
#' Retrieves the foundational geometric coordinates and algebraic proportions of regular polyhedra derived directly from Book XIII of Euclid's Elements.
#'
#' @return
#' Returns a named \code{list} containing the fundamental spatial constants: \code{phi} (Golden Ratio), \code{octahedron_vertices}, and \code{urn_record}.
#'
#' @examples
#' # Retrieve the immutable Euclidean constants for verification:
#' ancient_constants <- matrix_euclid_constants()
#' ancient_constants$phi
#'
#' @export
#'
matrix_euclid_constants <- function() {

  # The Golden Ratio - the fundamental law of spatial harmony
  golden_ratio <- (1 + sqrt(5)) / 2

  # The six Euclidean primary coordinates of the octahedron space-cross
  vertices <- matrix(c(
    1,  0,  0,
    -1,  0,  0,
    0,  1,  0,
    0, -1,  0,
    0,  0,  1,
    0,  0, -1
  ), ncol = 3, byrow = TRUE)
  colnames(vertices) <- c("x", "y", "z")

  # The academic data package
  euclid_matrix <- list(
    phi = golden_ratio,
    octahedron_vertices = vertices,
    urn_record = "urn:cts:greekLit:tlg1799.tlg001"
  )

  message("// KATA LOG: Accessing Euclid's Elements (Book XIII) via 'theaitetos' continuous source registry.")
  return(euclid_matrix)
}


# ==========================================================================
# >> EMPIRICAL BRIDGE LAYER: REAL-WORLD SCAN RECONSTRUCTION & MATCHING
# ==========================================================================

#' @title Reconstruct Empirical Scan Data & Compare Against Euclidean Resonance Fields
#'
#' @description
#' Opens the \code{theaitetos} framework to direct real-world empirical observations
#' (such as microscopy scans, crystallographic diffraction grids, or 3D sensor
#' point clouds). The function normalizes arbitrary spatial measurements onto
#' the canonical \code{[-2.5, 2.5]} boundary plane, reconstructs a continuous
#' 200x200 scalar field via inverse-distance kernel interpolation, and evaluates
#' structural resonance similarity against the four ideal octahedral reference
#' modes (\code{"baseline"}, \code{"fluorite"}, \code{"capsid"}, and \code{"universe"}).
#'
#' @details
#' \bold{Canonical Boundary Plane:} In the context of \pkg{theaitetos}, the
#' \emph{canonical boundary plane} denotes a standardized, scale-normalized 2D
#' projection domain (bounded within \eqn{[-2.5, 2.5]^2} after centering and
#' min-max scaling of the input coordinates). Drawing conceptually on the
#' holographic boundary-bulk correspondence (see 't Hooft, 1993; Susskind, 1995),
#' this plane serves as a common lower-dimensional reference frame onto which
#' both empirical point clouds or sensor measurements and ideal Euclidean
#' polyhedral wave modes (derived from the regular octahedron of Theaetetus
#' and Euclid, Book XIII) are projected and interpolated onto a uniform 200x200
#' grid. By mapping disparate physical or biological measurements onto this
#' invariant 2D boundary, structural symmetries and resonance similarities can be
#' quantified directly via normalized correlation metrics without coordinate-system
#' artifacts.
#'
#' \bold{Four-Step Empirical Research Workflow:}
#' \enumerate{
#'   \item \bold{Coordinate Normalization:} Maps arbitrary empirical \code{X} and \code{Y}
#'   scan coordinates onto the standardized \code{[-2.5, 2.5]} Euclidean boundary plane.
#'   \item \bold{Virtual Field Reconstruction:} Interpolates discrete sensor or scan points
#'   onto a continuous 200x200 grid (\code{X}, \code{Y}, \code{Intensitaet}) compatible
#'   with \code{\link{plot_quantum_hologram}}.
#'   \item \bold{Resonance Validation:} Computes normalized Pearson correlation and
#'   root-mean-square deviation (RMSD) against all four unattenuated reference models
#'   from \code{\link{generate_dynamic_octahedron}}.
#'   \item \bold{Residual Extraction:} Returns both the reconstructed empirical field and
#'   the spatial residual field (\code{empirical - best_reference}) for direct visual inspection.
#' }
#'
#' @param scan_data A \code{data.frame} (or \code{matrix} with at least 3 columns)
#'   containing empirical measurements with columns \code{X}, \code{Y}, and \code{Intensitaet}
#'   (or three numeric columns in that order).
#' @param bandwidth Numerical value. Spatial smoothing kernel width on the normalized
#'   \code{[-2.5, 2.5]} plane. Default is \code{0.25}.
#' @param t Numerical value. Time-phase parameter passed to the reference models. Default is \code{0}.
#' @param rotate Logical. Passed to \code{\link{generate_dynamic_octahedron}} for reference
#'   comparison. Default is \code{TRUE}.
#'
#' @return
#' Returns a named \code{list} containing:
#' \itemize{
#'   \item \code{reconstructed_field}: A 40,000-row \code{data.frame} (\code{X}, \code{Y}, \code{Intensitaet})
#'   ready for direct rendering via \code{\link{plot_quantum_hologram}}.
#'   \item \code{residual_field}: A \code{data.frame} (\code{X}, \code{Y}, \code{Intensitaet}) showing
#'   the absolute deviation between the empirical scan and the closest ideal resonance mode.
#'   \item \code{best_match}: Character string naming the closest ideal reference mode.
#'   \item \code{resonance_scores}: A \code{data.frame} ranking all four reference modes by
#'   structural correlation (\code{correlation}) and normalized error (\code{normalized_rmsd}).
#' }
#'
#' @examples
#' # Simulate an empirical scan sample ("Phenomenon Kata-XYZ001")
#' set.seed(42)
#' sample_scan <- data.frame(
#'   X = runif(120, -10, 10),
#'   Y = runif(120, -10, 10)
#' )
#' sample_scan$Intensitaet <- cos(2.5 * sqrt(sample_scan$X^2 + sample_scan$Y^2))^2
#'
#' # Reconstruct virtual field and match against ideal Euclidean modes
#' result <- reconstruct_empirical_field(sample_scan, rotate = FALSE)
#' result$best_match
#' result$resonance_scores
#'
#' @export
#' @importFrom stats cor sd
reconstruct_empirical_field <- function(scan_data, bandwidth = 0.25, t = 0, rotate = TRUE) {

  # Eingabedaten pruefen: Matrix oder Data Frame mit mindestens 3 Spalten
  if (is.matrix(scan_data)) {
    scan_data <- as.data.frame(scan_data)
  }
  if (!is.data.frame(scan_data) || ncol(scan_data) < 3) {
    stop("scan_data must be a data.frame or matrix with at least 3 columns (X, Y, Intensitaet).")
  }

  # Spalten sauber zuordnen, falls andere Spaltennamen aus einem echten Messgeraet kommen
  if (all(c("X", "Y", "Intensitaet") %in% names(scan_data))) {
    pts <- scan_data[, c("X", "Y", "Intensitaet")]
  } else {
    pts <- scan_data[, 1:3]
    names(pts) <- c("X", "Y", "Intensitaet")
  }

  # Fehlende Messwerte (NA) herausfiltern und Mindestanzahl an Scanpunkten sicherstellen
  pts <- pts[stats::complete.cases(pts), ]
  if (nrow(pts) < 4) {
    stop("scan_data must contain at least 4 complete observations.")
  }
  if (!is.numeric(bandwidth) || length(bandwidth) != 1 || bandwidth <= 0) {
    stop("bandwidth must be a single positive number.")
  }

  # 1. Normalize empirical spatial coordinates onto canonical [-2.5, 2.5] plane
  # 1. Schritt: Reale Scan-Koordinaten auf die euklidische Grenzflaeche [-2.5, 2.5] normieren
  scale_to_plane <- function(v) {
    rng <- range(v)
    if (diff(rng) == 0) return(rep(0, length(v)))
    -2.5 + 5 * (v - rng[1]) / diff(rng)
  }

  sx <- scale_to_plane(pts$X)
  sy <- scale_to_plane(pts$Y)
  sz <- as.numeric(pts$Intensitaet)

  # 2. Reconstruct continuous 200x200 scalar field via Gaussian kernel smoothing
  # 2. Schritt: Kontinuierliches 200x200 Raumzeit-Gitter virtuell zusammensetzen
  grid_size <- 200
  raumzeit_grid <- expand.grid(
    X = seq(-2.5, 2.5, length.out = grid_size),
    Y = seq(-2.5, 2.5, length.out = grid_size)
  )

  gx <- raumzeit_grid$X
  gy <- raumzeit_grid$Y
  num_sum <- numeric(length(gx))
  den_sum <- numeric(length(gx))
  inv_two_bw2 <- 1 / (2 * bandwidth^2)


  # Gauss-Glaettung XD : Jeder reale Messpunkt strahlt weich auf seine Nachbarpunkte aus
  for (i in seq_len(nrow(pts))) {
    d2 <- (gx - sx[i])^2 + (gy - sy[i])^2
    w <- exp(-d2 * inv_two_bw2)
    num_sum <- num_sum + w * sz[i]
    den_sum <- den_sum + w
  }

  reconstructed_intensity <- ifelse(den_sum > 1e-12, num_sum / den_sum, mean(sz))
  reconstructed_field <- data.frame(
    X = gx,
    Y = gy,
    Intensitaet = reconstructed_intensity
  )

  # 3. Compare reconstructed field against all four ideal Euclidean reference modes
  # 3. Schritt: Virtuelles Scanfeld mit allen vier idealen Resonanz-Modi abgleichen
  modes <- c("baseline", "fluorite", "capsid", "universe")
  norm_vec <- function(v) {
    s <- stats::sd(v)
    if (is.na(s) || s == 0) return(rep(0, length(v)))
    (v - mean(v)) / s
  }

  emp_norm <- norm_vec(reconstructed_field$Intensitaet)
  scores_list <- lapply(modes, function(m) {
    ref_field <- generate_dynamic_octahedron(mode = m, t = t, rotate = rotate)
    ref_norm <- norm_vec(ref_field$Intensitaet)
    r_val <- suppressWarnings(stats::cor(emp_norm, ref_norm))
    if (is.na(r_val)) r_val <- 0
    rmsd_val <- sqrt(mean((emp_norm - ref_norm)^2))
    data.frame(
      mode = m,
      correlation = round(r_val, 4),
      normalized_rmsd = round(rmsd_val, 4),
      stringsAsFactors = FALSE
    )
  })

  # Beste Uebereinstimmung an die erste Stelle sortieren :D
  resonance_scores <- do.call(rbind, scores_list)
  resonance_scores <- resonance_scores[order(-resonance_scores$correlation, resonance_scores$normalized_rmsd), ]
  rownames(resonance_scores) <- NULL

  best_match <- resonance_scores$mode[1]
  best_ref <- generate_dynamic_octahedron(mode = best_match, t = t, rotate = rotate)

  # 4. Compute spatial residual field (compatible with plot_quantum_hologram)
  # 4. Schritt: Differenzfeld (Reales Objekt minus ideales Modell) berechnen fuer plot_quantum_hologram()
  emp_scaled <- (reconstructed_field$Intensitaet - min(reconstructed_field$Intensitaet)) /
    max(diff(range(reconstructed_field$Intensitaet)), 1e-12)
  ref_scaled <- (best_ref$Intensitaet - min(best_ref$Intensitaet)) /
    max(diff(range(best_ref$Intensitaet)), 1e-12)

  residual_field <- data.frame(
    X = gx,
    Y = gy,
    Intensitaet = abs(emp_scaled - ref_scaled)
  )

  # Komplettes Ergebnisobjekt fuer Forscher und automatisierte Pipelines zurueckgeben
  return(list(
    reconstructed_field = reconstructed_field,
    residual_field = residual_field,
    best_match = best_match,
    resonance_scores = resonance_scores
  ))
}


# mein Wunsch ist mein Herzensprojekt zu oeffenen und praxisnah - nutzenbringend zu gestalten...
# Offene Datenschnittstelle: Jeder Forscher und jede Pipeline kann eigene Messdaten (data.frame oder matrix aus Mikroskopie, Kristallografie oder 3D-Sensoren) einspeisen :D
# Nahtlose Integration: Sowohl reconstructed_field als auch residual_field lassen sich direkt mit meinem bestehenden plot_quantum_hologram() visualisieren.
