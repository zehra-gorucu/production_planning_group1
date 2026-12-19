# Assignment 4 - Single new facility: rectilinear and Euclidean minisum.
# Lecture examples: five suppliers, university (Examples 10.5 and 10.8).
sf_example <- function(example = "suppliers") {
  if (identical(example, "university")) {
    paste("Business,5,13,31", "Education,8,18,28", "Engineering,0,0,19",
          "Humanities,6,3,53", "Law,14,20,32", "Science,10,12,41", sep = "\n")
  } else {
    paste("S1,1,1,5", "S2,5,2,6", "S3,2,8,2", "S4,4,4,4", "S5,8,6,8", sep = "\n")
  }
}

sf_median <- function(z, w, nm) {
  o <- order(z, seq_along(z))
  z <- z[o]; w <- w[o]; nm <- nm[o]
  cw <- cumsum(w); half <- sum(w)/2
  # Positive-weight coordinates determine the endpoints of the optimal interval.
  pos <- which(w > 0)
  cp <- cumsum(w[pos])
  k <- which(cp >= half)[1L]
  lo <- z[pos[k]]
  hi <- lo
  if (k < length(pos) && cp[k] == half) hi <- z[pos[k+1L]]
  list(lo = lo, hi = hi, table = data.frame(Point = nm, Coordinate = z,
       Weight = w, `Cumulative weight` = cw,
       Status = ifelse(seq_along(z) == pos[k], "Median",
                ifelse(hi != lo & seq_along(z) == pos[min(k + 1L, length(pos))], "Median (upper end)", "")),
       check.names = FALSE))
}

sf_weiszfeld <- function(p, w, tol = 1e-8, max_iter = 1000L) {
  keep <- w > 0; p <- p[keep, , drop = FALSE]; w <- w[keep]
  # Normalized weights improve numerical stability without changing the solution.
  wn <- w/sum(w)
  x <- colSums(p * wn)
  distance <- function(z) sqrt(rowSums(sweep(p, 2L, z, "-")^2))
  cost <- function(z) sum(w * distance(z))
  hist <- data.frame(Iteration = 0L, x = x[1L], y = x[2L],
                     `Weighted distance` = cost(x), Step = 0, check.names = FALSE)
  converged <- FALSE
  note <- "Iteration limit reached; the displayed solution is approximate."
  for (i in seq_len(max_iter)) {
    d <- distance(x)
    # Modified update at an existing point, avoiding division by zero.
    hit <- d == 0
    if (all(hit)) {
      converged <- TRUE; note <- "All positive-weight points coincide."; break
    }
    a <- wn[!hit]/d[!hit]
    pp <- p[!hit, , drop = FALSE]
    next_x <- colSums(pp * (a/sum(a)))
    if (any(hit)) {
      residual <- colSums(sweep(pp, 2L, x, "-") * a)
      r <- sqrt(sum(residual^2)); at_weight <- sum(wn[hit])
      if (r <= at_weight) {
        converged <- TRUE; note <- "Optimality condition met at an existing point."; break
      }
      eta <- at_weight/r
      next_x <- (1-eta)*next_x + eta*x
    }
    # When the optimum is an existing point, plain Weiszfeld only creeps towards it.
    # Test the optimality condition at the nearest existing point and stop there if it holds.
    kk <- which.min(distance(next_x))
    dk <- sqrt(rowSums(sweep(p[-kk, , drop = FALSE], 2L, p[kk, ], "-")^2))
    if (all(dk > 0)) {
      pull <- colSums(sweep(p[-kk, , drop = FALSE], 2L, p[kk, ], "-") * (wn[-kk] / dk))
      if (sqrt(sum(pull^2)) <= wn[kk]) {
        hist[nrow(hist)+1L, ] <- list(i, p[kk, 1L], p[kk, 2L], cost(p[kk, ]), sqrt(sum((p[kk, ]-x)^2)))
        x <- p[kk, ]
        converged <- TRUE; note <- "Optimality condition met at an existing point."; break
      }
    }
    step <- sqrt(sum((next_x-x)^2))
    hist[nrow(hist)+1L, ] <- list(i, next_x[1L], next_x[2L], cost(next_x), step)
    x <- next_x
    if (step <= tol) {
      converged <- TRUE; note <- "Converged to the requested step tolerance."; break
    }
  }
  list(x = x, history = hist, converged = converged, note = note)
}

single_facility_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::sidebarLayout(
    shiny::sidebarPanel(
      shiny::h3("Single New Facility"),
      shiny::helpText("Minimize total weighted distance using the rectilinear weighted median or Euclidean Weiszfeld method."),
      shiny::selectInput(ns("example"), "Lecture example", c("Five suppliers (weighted median)" = "suppliers", "University (Examples 10.5 and 10.8)" = "university")),
      shiny::textAreaInput(ns("points"), "Existing points (name, x, y, weight)", sf_example(), rows = 9),
      shiny::numericInput(ns("tol"), "Weiszfeld step tolerance", value = 1e-8, min = 1e-12, max = 1, step = 1e-8),
      shiny::numericInput(ns("limit"), "Maximum iterations", value = 1000, min = 1, max = 5000, step = 1),
      shiny::helpText("One point per line. Separate fields with commas and use a dot for decimals. Weights must be nonnegative with a positive total. Zero-weight points do not affect the solution.")
    ),
    shiny::mainPanel(
      shiny::h3("Rectilinear minisum (weighted median)"),
      shiny::textOutput(ns("median_summary")),
      shiny::helpText("Sort each coordinate separately. The first cumulative weight reaching half of the total gives a median. An exact half may give an interval of optimal coordinates."),
      shiny::h4("Sorted by x"),
      shiny::div(style = "max-width:100%; overflow-x:auto;", shiny::tableOutput(ns("xtab"))),
      shiny::h4("Sorted by y"),
      shiny::div(style = "max-width:100%; overflow-x:auto;", shiny::tableOutput(ns("ytab"))),
      shiny::h3("Euclidean minisum (Weiszfeld method)"),
      shiny::textOutput(ns("weis_summary")),
      shiny::helpText("Start at the centre of gravity. At each step, use weights divided by the current distances to compute the next weighted average. The method checks optimality at coincident points to avoid division by zero."),
      shiny::plotOutput(ns("plot"), height = "420px"),
      shiny::h4("Weiszfeld iterations"),
      shiny::div(style = "max-height:420px; overflow:auto;", shiny::tableOutput(ns("history")))
    )
  )
}

single_facility_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observeEvent(input$example, {
      shiny::updateTextAreaInput(session, "points", value = sf_example(input$example))
    }, ignoreInit = TRUE)
    data <- shiny::reactive({
      lines <- trimws(strsplit(input$points, "\n", fixed = TRUE)[[1L]])
      lines <- lines[nzchar(lines)]
      shiny::validate(shiny::need(length(lines) > 0L && length(lines) <= 500L, "Enter 1 to 500 points."))
      fields <- strsplit(lines, ",", fixed = TRUE)
      shiny::validate(shiny::need(all(lengths(fields) == 4L), "Each row needs name, x, y, weight."))
      m <- do.call(rbind, lapply(fields, trimws))
      nm <- m[,1L]
      v <- matrix(suppressWarnings(as.numeric(m[,-1L,drop=FALSE])), nrow = nrow(m))
      shiny::validate(shiny::need(all(nzchar(nm)) && !anyDuplicated(nm), "Point names must be nonempty and unique."),
        shiny::need(all(is.finite(v)), "Coordinates and weights must be finite numbers."),
        shiny::need(all(v[,3L] >= 0) && is.finite(sum(v[,3L])) && sum(v[,3L]) > 0, "Weights must be nonnegative with a finite positive total."),
        shiny::need(all(abs(v) <= 1e100), "Input magnitude is too large."))
      list(nm = nm, p = v[,1:2,drop=FALSE], w = v[,3L])
    })
    med <- shiny::reactive({
      d <- data(); x <- sf_median(d$p[,1L], d$w, d$nm); y <- sf_median(d$p[,2L], d$w, d$nm)
      z <- c(x$lo,y$lo)
      list(x=x,y=y,z=z,cost=sum(d$w*rowSums(abs(sweep(d$p,2L,z,"-")))))
    })
    weis <- shiny::reactive({
      d <- data()
      shiny::validate(shiny::need(length(input$tol)==1L && is.finite(input$tol) && input$tol >= 1e-12 && input$tol <= 1, "Tolerance must be between 1e-12 and 1."),
        shiny::need(length(input$limit)==1L && is.finite(input$limit) && input$limit >= 1 && input$limit <= 5000 && input$limit == floor(input$limit), "Maximum iterations must be a whole number from 1 to 5000."))
      sf_weiszfeld(d$p,d$w,input$tol,as.integer(input$limit))
    })
    fmt <- function(x) formatC(x, digits=4, format="f", big.mark=",")
    interval <- function(lo,hi) if (lo == hi) fmt(lo) else paste0("[",fmt(lo),", ",fmt(hi),"]")
    output$median_summary <- shiny::renderText({
      d <- data(); m <- med()
      paste0("Total weight: ",fmt(sum(d$w))," | Half weight: ",fmt(sum(d$w)/2),
             " | Optimal x: ",interval(m$x$lo,m$x$hi)," | Optimal y: ",interval(m$y$lo,m$y$hi),
             " | Minimum weighted rectilinear distance: ",fmt(m$cost))
    })
    output$xtab <- shiny::renderTable(med()$x$table, digits=4)
    output$ytab <- shiny::renderTable(med()$y$table, digits=4)
    output$weis_summary <- shiny::renderText({
      a <- weis(); h <- a$history; last <- nrow(h)
      paste0("Gravity start: (",fmt(h$x[1L]),", ",fmt(h$y[1L]),") | ",
             if(a$converged) "Converged solution" else "Current estimate",": (",fmt(a$x[1L]),", ",fmt(a$x[2L]),") | Weighted Euclidean distance: ",
             fmt(h[["Weighted distance"]][last])," | Iterations: ",h$Iteration[last],". ",a$note)
    })
    output$history <- shiny::renderTable({
      h <- weis()$history
      h$Step <- formatC(h$Step, format="e", digits=3)
      h
    },digits=6)
    output$plot <- shiny::renderPlot({
      d <- data(); m <- med(); a <- weis(); h <- a$history
      p <- d$p
      plot(p[,1L],p[,2L], type="n", asp=1, xlab="x",ylab="y",main="Existing points and location solutions")
      grid()
      if(m$x$lo != m$x$hi || m$y$lo != m$y$hi) rect(m$x$lo,m$y$lo,m$x$hi,m$y$hi,col=grDevices::adjustcolor("#d97706",alpha.f=0.18),border="#d97706",lwd=2)
      points(p[,1L],p[,2L],pch=19,col="#287b83",cex=0.7+1.5*sqrt(d$w/max(d$w)))
      text(p[,1L],p[,2L],labels=d$nm,pos=3,cex=0.75)
      lines(h$x,h$y,col="#315caa",lty=2,lwd=2)
      points(h$x[1L],h$y[1L],pch=18,col="#6b7280",cex=1.6)
      points(m$z[1L],m$z[2L],pch=8,col="#d97706",cex=1.6,lwd=2)
      points(a$x[1L],a$x[2L],pch=4,col="#315caa",cex=1.6,lwd=2)
      legend("topright",legend=c("Existing points","Gravity start","Weighted median","Weiszfeld solution / path"),pch=c(19,18,8,4),col=c("#287b83","#6b7280","#d97706","#315caa"),bty="n",cex=0.75)
    })
  })
}
