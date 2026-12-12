# Session 4 - Effect measures and confidence intervals, step by step (shinydashboard)
# Biostatistics for Oncologists - Dr Atanu Bhattacharjee, University of Dundee
#
# Every measure in the Session 4 pre-read has its own menu item. The numbers come from
# the built-in colon cancer trial (survival::colon; Moertel et al., N Engl J Med 1990)
# with the columns chosen by the user, from an uploaded CSV, or from numbers typed in.
# Nothing is calculated until Calculate is pressed. Each calculation is shown one step
# at a time in plain language: what is considered, how it is worked out, what comes out.

library(shiny)
library(shinydashboard)
library(survival)
library(ggplot2)

colon <- survival::colon
TEAL <- "#3563C9"; CORAL <- "#EC7A33"; PURPLE <- "#B03A8C"; GREY <- "#a3adc2"
fmt <- function(x, d = 2) formatC(as.numeric(x), format = "f", digits = d)
pv <- function(p) if (p < 0.0001) "< 0.0001" else fmt(p, 4)
`%||%` <- function(a, b) if (is.null(a) || length(a) == 0) b else a
esc <- function(x) htmltools::htmlEscape(as.character(x))

# ---------------------------------------------------------------- small HTML helpers
htab <- function(df, style = "max-width:760px") {
  tags$table(class = "table table-condensed", style = style,
    tags$thead(tags$tr(lapply(enc2utf8(names(df)), function(n) { Encoding(n) <- "UTF-8"; tags$th(HTML(n)) }))),
    tags$tbody(lapply(seq_len(nrow(df)), function(i) tags$tr(lapply(df[i, , drop = TRUE], function(v) tags$td(HTML(as.character(v))))))))
}
eqb <- function(...) div(class = "eq", HTML(paste(..., sep = "<br>")))
st <- function(title, text = NULL, eq = NULL, body = NULL, plot = NULL, h = 320) list(title = title, text = text, eq = eq, body = body, plot = plot, h = h)
people <- function(n_ev, n_no, perc) {
  if (perc) { e <- round(100 * n_ev / (n_ev + n_no)); n_ev <- e; n_no <- 100 - e }
  div(class = "ppl", lapply(seq_len(n_ev), function(i) icon("user", style = paste0("color:", CORAL))),
                     lapply(seq_len(n_no), function(i) icon("user", style = paste0("color:", TEAL))))
}
iconarray <- function(k, col) div(class = "ppl", lapply(1:100, function(i) icon("user", style = paste0("color:", if (i <= k) col else "#d6e2e4"))))
theme_s4 <- theme_minimal(base_size = 15) + theme(panel.grid.minor = element_blank(), legend.position = "top")

css <- "
body,.content-wrapper,.wrapper{background:#F7F8FC!important;font-family:'Source Sans 3','Segoe UI',system-ui,sans-serif;font-size:16.5px;color:#1f2a3d}
.main-header .logo{font-weight:700;color:#1F3A93!important;background:#fff!important;font-size:19px}
.main-header .navbar{background:#fff!important;border-bottom:1px solid #E4E8F2}
.skin-black .main-sidebar,.skin-black .left-side{background:#F2F4FB}
.skin-black .sidebar-menu>li>a{color:#1f2a3d;font-size:14.5px;white-space:normal;border-radius:0 22px 22px 0;margin-right:10px}
.skin-black .sidebar-menu>li.active>a,.skin-black .sidebar-menu>li:hover>a{background:#DDE6FA;color:#1F3A93;border-left-color:#3563C9;font-weight:600}
.skin-black .sidebar-menu>li.header{background:transparent;color:#B03A8C;font-weight:800;font-size:12.5px;letter-spacing:.03em;padding-top:16px}
.box{border-radius:14px;border-top:0;box-shadow:0 1px 3px rgba(20,40,50,.08);background:#fff}
.box h4{font-size:15px;color:#1F3A93;font-weight:700;margin:10px 0 2px;border-top:1px solid #E4E8F2;padding-top:8px}
.box-header .box-title{font-weight:700;color:#1F3A93}
.hero{display:flex;gap:18px;align-items:center;background:#fff;border-radius:16px;padding:18px 22px;margin-bottom:14px;box-shadow:0 1px 3px rgba(20,40,50,.08);border-left:8px solid #3563C9}
.hero .hicon{flex:none;width:64px;height:64px;border-radius:50%;background:#E9EFFC;color:#1F3A93;display:grid;place-items:center;font-size:28px}
.hero h1{font-size:30px;font-weight:800;margin:0;color:#172033}.hero p{margin:4px 0 0;font-size:17px;color:#56607a}
.eq{font-family:Cambria,'Times New Roman',serif;font-size:19px;background:#F7F8FC;border:1px solid #DDE2EE;border-radius:10px;padding:12px 16px;margin:10px 0;line-height:1.85;overflow-x:auto}
.formula{background:#FBEFF7;border:1px solid #EBC6DF;color:#5E1D4B}
.nav-tabs-custom{border-radius:14px;box-shadow:0 1px 3px rgba(20,40,50,.08)}
.nav-tabs-custom>.nav-tabs>li>a{font-size:16.5px;font-weight:600;color:#56607a}
.nav-tabs-custom>.nav-tabs>li.active{border-top-color:#3563C9}.nav-tabs-custom>.nav-tabs>li.active>a{color:#1F3A93}
.illbox{background:#fffdf6;border:1px solid #f1e6c6;border-radius:14px;padding:10px;margin-bottom:12px}
svg.ill{width:100%;height:auto;display:block}
.hand{font-family:'Caveat',cursive}
.tcard{border-radius:12px;padding:12px 16px;margin-bottom:12px;border:1px solid}
.tcard p,.example p{font-size:16.5px;line-height:1.6;margin:6px 0 0}
.tcard-h{font-weight:800;font-size:16px;display:flex;gap:8px;align-items:center}
.c1{background:#E7F5EC;border-color:#A9DDBC}.c1 .tcard-h{color:#1E6B3A}
.c2{background:#E6F1FB;border-color:#B5D4F4}.c2 .tcard-h{color:#0C447C}
.c3{background:#F1ECFB;border-color:#D3C6F0}.c3 .tcard-h{color:#4B2E91}
.c4{background:#FAECE7;border-color:#F5C4B3}.c4 .tcard-h{color:#712B13}
.example{background:#FAEEDA;border:1px solid #FAC775;border-radius:12px;padding:12px 16px}.example .tcard-h{color:#633806}
.step-card{border-left:6px solid #3563C9;background:#fff;border-radius:12px;padding:6px 4px 4px 18px}
.step-title{font-size:23px;font-weight:700;color:#1F3A93;margin:0 0 8px}
.step-text{font-size:17.5px;max-width:85ch;line-height:1.65}
.answer{background:#E9EFFC;border:1px solid #BCCDF3;border-radius:14px;padding:14px 18px;font-size:18px;color:#1F3A93;margin-bottom:12px;display:flex;gap:12px;align-items:center}
.answer b{font-size:23px}
.wait{background:#fff8d9;border:1px solid #efe2a8;border-radius:12px;padding:12px 16px;font-size:17px;margin-bottom:12px}
.big{font-size:30px;font-weight:800;color:#1F3A93}
.yes{color:#993C1D;font-weight:700}.no{color:#1F3A93;font-weight:700}
.ppl i{font-size:19px;margin:2px}
.dots span{display:inline-block;width:13px;height:13px;border-radius:50%;background:#DDE2EE;margin-right:6px}.dots span.on{background:#3563C9}
.small-note{color:#56607a;font-size:14.5px}
table.table{font-size:15px;background:#fff} table.table th{background:#EEF1F8}
.btn-success,.btn-success:hover,.btn-success:focus{background:#3563C9;border-color:#3563C9;color:#fff!important}.btn{border-radius:22px;padding:7px 18px}
.home-grid{display:grid;grid-template-columns:repeat(auto-fill,minmax(250px,1fr));gap:14px}
.hcard{background:#fff;border-radius:14px;padding:14px 16px;box-shadow:0 1px 3px rgba(20,40,50,.08);cursor:pointer;border-top:5px solid #3563C9;transition:transform .15s}
.hcard:hover{transform:translateY(-3px)}.hcard b{font-size:17px;color:#172033;display:block}.hcard span{color:#56607a;font-size:15px}
.hcard .ic{color:#3563C9;font-size:22px;margin-bottom:6px;display:block}
.hgroup{font-size:14px;font-weight:800;color:#B03A8C;margin:18px 0 8px}
.welcome{background:#fff;border-radius:16px;padding:20px 24px;box-shadow:0 1px 3px rgba(20,40,50,.08);margin-bottom:10px}
.welcome h1{font-weight:800;font-size:32px;margin:0 0 6px}.welcome p{font-size:17.5px;max-width:90ch}
.how{display:grid;grid-template-columns:repeat(auto-fit,minmax(200px,1fr));gap:12px;margin-top:10px}
.how div{background:#F4F6FB;border-radius:12px;padding:12px 14px;font-size:16px}.how b{color:#1F3A93;font-size:17px;display:block}
@media (prefers-reduced-motion:reduce){*{transition:none!important}}
.meaning{background:#FFF6EC;border:1px solid #F6D2B0;border-radius:12px;padding:12px 18px}.meaning p{font-size:18px;line-height:1.6;margin:6px 0}
.hero{border-left-color:#EC7A33}.hcard{border-top-color:#3563C9}.hcard:nth-child(3n+2){border-top-color:#EC7A33}.hcard:nth-child(3n){border-top-color:#B03A8C}
"

# ---------------------------------------------------------------- stepper module
stepUI <- function(id) { ns <- NS(id)
  tagList(div(style = "display:flex;justify-content:space-between;align-items:center;flex-wrap:wrap;gap:10px;margin-bottom:10px",
              uiOutput(ns("dots")), div(actionButton(ns("back"), "Back", icon = icon("arrow-left")), actionButton(ns("nxt"), "Next", icon = icon("arrow-right"), class = "btn-success"))),
          div(class = "step-card", uiOutput(ns("step")), uiOutput(ns("plotwrap")))) }
stepServer <- function(id, steps) moduleServer(id, function(input, output, session) {
  k <- reactiveVal(1); n <- reactive(length(steps()))
  observeEvent(steps(), k(1))
  observeEvent(input$nxt, k(if (k() >= n()) 1 else k() + 1))
  observeEvent(input$back, k(max(1, k() - 1)))
  cur <- reactive({ s <- steps(); req(length(s)); s[[min(k(), length(s))]] })
  output$dots <- renderUI(div(class = "dots", lapply(seq_len(n()), function(i) span(class = if (i <= k()) "on" else ""))))
  output$step <- renderUI({ s <- cur(); i <- min(k(), n())
    tagList(p(class = "step-title", sprintf("Step %d of %d · %s", i, n(), s$title)),
            if (!is.null(s$text)) p(class = "step-text", HTML(s$text)), s$eq, s$body) })
  output$plotwrap <- renderUI({ s <- cur(); if (is.null(s$plot)) return(NULL); plotOutput(session$ns("plot"), height = paste0(s$h, "px")) })
  output$plot <- renderPlot({ s <- cur(); req(s$plot); s$plot() })
})

# ---------------------------------------------------------------- illustrations and theory
# Hand-drawn style pictures (inline SVG) and plain-language explanations for every measure.

INK <- "#2b3a42"
pers <- function(x, y, col, s = 1, fill = "none") sprintf(
  '<g transform="translate(%s,%s) scale(%s)" stroke="%s" stroke-width="2.6" fill="none" stroke-linecap="round"><circle cx="0" cy="-20" r="7" fill="%s"/><path d="M0 -12 L0 8 M-10 -4 L10 -4 M0 8 L-7 22 M0 8 L7 22"/></g>',
  x, y, s, col, fill)
row_people <- function(x0, y, n, k, colk, col = "#9aa9b0", dx = 30, s = 0.9) paste(vapply(seq_len(n), function(i) pers(x0 + (i - 1) * dx, y, if (i <= k) colk else col, s, if (i <= k) paste0(colk, "33") else "none"), ""), collapse = "")
hand <- function(x, y, txt, size = 22, col = INK, anchor = "start", weight = 600) sprintf('<text x="%s" y="%s" class="hand" font-size="%s" fill="%s" text-anchor="%s" font-weight="%s">%s</text>', x, y, size, col, anchor, weight, txt)
arrow <- function(x1, y1, x2, y2, col = INK) sprintf('<path d="M%s %s L%s %s" stroke="%s" stroke-width="2.4" fill="none" marker-end="url(#ah)" stroke-linecap="round"/>', x1, y1, x2, y2, col)
svgw <- function(w, h, body) HTML(sprintf('<svg viewBox="0 0 %d %d" class="ill" role="img"><defs><marker id="ah" viewBox="0 0 10 10" refX="8" refY="5" markerWidth="7" markerHeight="7" orient="auto"><path d="M0 0L10 5L0 10z" fill="%s"/></marker></defs><g filter="url(#rough)">%s</g></svg>', w, h, INK, body))
stair <- function(pts, col, x0 = 60, y0 = 230, sx = 40, sy = 180) { d <- sprintf("M%s %s", x0, y0 - sy); s <- 1
  for (p in pts) { d <- paste0(d, sprintf(" L%s %s L%s %s", x0 + p[1] * sx, y0 - s * sy, x0 + p[1] * sx, y0 - p[2] * sy)); s <- p[2] }
  sprintf('<path d="%s L%s %s" stroke="%s" stroke-width="3.2" fill="none" stroke-linejoin="round"/>', d, x0 + 10 * sx, y0 - s * sy, col) }
axes2 <- function(x0 = 60, y0 = 230, w = 400, h = 190) sprintf('<path d="M%s %s L%s %s M%s %s L%s %s" stroke="%s" stroke-width="2" fill="none"/>', x0, y0 - h, x0, y0, x0, y0, x0 + w, y0, INK)

ILL <- list(
  risk = svgw(520, 300, paste0(row_people(40, 80, 10, 3, CORAL), hand(20, 135, "10 patients, 3 with a severe side effect", 21),
    hand(40, 190, "risk = 3 ÷ 10 = 0.30", 26, TEAL), hand(40, 225, "everyone goes underneath", 18, "#4d5e69"),
    hand(290, 190, "odds = 3 ÷ 7 = 0.43", 26, CORAL), hand(290, 225, "only those without it underneath", 17, "#4d5e69"),
    '<path d="M60 255 Q260 290 470 255" stroke="#d6e2e4" stroke-width="2" fill="none"/>', hand(260, 290, "same top, different bottom", 18, PURPLE, "middle"))),
  rr = svgw(520, 300, paste0(hand(20, 40, "Treated", 22, TEAL), row_people(40, 95, 10, 2, CORAL), hand(330, 105, "2 of 10 = 0.2", 22),
    hand(20, 160, "Not treated", 22, CORAL), row_people(40, 215, 10, 4, CORAL), hand(330, 225, "4 of 10 = 0.4", 22),
    hand(40, 285, "risk ratio = 0.2 ÷ 0.4 = 0.5  →  half the risk", 26, TEAL))),
  or = svgw(520, 300, paste0(hand(20, 40, "Treated: 2 had it, 8 did not", 21, TEAL), row_people(40, 95, 10, 2, CORAL), hand(360, 105, "odds 2 ÷ 8 = 0.25", 20),
    hand(20, 160, "Not treated: 4 had it, 6 did not", 21, CORAL), row_people(40, 215, 10, 4, CORAL), hand(360, 225, "odds 4 ÷ 6 = 0.67", 20),
    hand(40, 280, "odds ratio = 0.25 ÷ 0.67 = 0.38", 24, PURPLE), hand(330, 280, "(risk ratio 0.5)", 19, "#4d5e69"))),
  rd = svgw(520, 300, paste0('<rect x="70" y="40" width="70" height="200" rx="6" fill="none" stroke="#9aa9b0" stroke-width="2"/><rect x="70" y="164" width="70" height="76" fill="', CORAL, '55" stroke="', CORAL, '" stroke-width="2"/>',
    '<rect x="230" y="40" width="70" height="200" rx="6" fill="none" stroke="#9aa9b0" stroke-width="2"/><rect x="230" y="140" width="70" height="100" fill="', CORAL, '55" stroke="', CORAL, '" stroke-width="2"/>',
    hand(105, 270, "Treated: 38 in 100", 19, TEAL, "middle"), hand(265, 270, "Not treated: 50 in 100", 19, CORAL, "middle"),
    '<path d="M310 140 L330 140 L330 164 L310 164" stroke="', PURPLE, '" stroke-width="3" fill="none"/>', hand(340, 145, "12 fewer", 24, PURPLE), hand(340, 172, "in every 100", 20, PURPLE),
    hand(340, 215, "risk difference", 22), hand(340, 240, "= 0.38 − 0.50 = −0.12", 20))),
  nnt = svgw(520, 300, paste0(hand(20, 40, "Treat 9 patients instead of the old way…", 22), row_people(40, 110, 8, 0, CORAL, TEAL, 50, 1.1), pers(440, 110, PURPLE, 1.1, paste0(PURPLE, "33")),
    sprintf('<circle cx="%s" cy="90" r="30" fill="none" stroke="%s" stroke-width="3" stroke-dasharray="5 5"/>', 40 + 8 * 50, PURPLE),
    hand(20, 190, "…and one of them is spared the event.", 22, PURPLE), hand(20, 232, "NNTB = treat 9 for one FEWER with the event (benefit)", 21, TEAL), hand(20, 264, "NNTH = treat N for one MORE with the event (harm)", 21, CORAL), hand(20, 292, "both = 1 ÷ |difference in risk|", 18, "#56607a"))),
  ormis = svgw(520, 300, paste0(axes2(), '<path d="M60 130 L460 130" stroke="', TEAL, '" stroke-width="3.2"/>', '<path d="M60 128 C200 135, 330 160, 440 225" stroke="', CORAL, '" stroke-width="3.2" fill="none"/>',
    hand(300, 120, "risk ratio stays 0.68", 20, TEAL), hand(250, 205, "odds ratio drifts", 20, CORAL), hand(60, 262, "rare event", 18, "#4d5e69"), hand(460, 262, "common event", 18, "#4d5e69", "end"),
    hand(440, 230, "0.25", 20, CORAL), hand(70, 50, "same treatment effect, two different numbers", 20, PURPLE))),
  mean = svgw(520, 300, paste0(paste(vapply(1:22, function(i) sprintf('<circle cx="%s" cy="%s" r="5" fill="%s55" stroke="%s"/>', 120 + round(30 * sin(i * 2.3)), 70 + i * 8 + round(10 * cos(i)), TEAL, TEAL), ""), collapse = ""),
    paste(vapply(1:22, function(i) sprintf('<circle cx="%s" cy="%s" r="5" fill="%s55" stroke="%s"/>', 330 + round(30 * sin(i * 1.7)), 40 + i * 8 + round(10 * cos(i * 1.3)), CORAL, CORAL), ""), collapse = ""),
    '<path d="M80 160 L160 160" stroke="', TEAL, '" stroke-width="4"/><path d="M290 130 L370 130" stroke="', CORAL, '" stroke-width="4"/>',
    hand(120, 280, "Treated: mean 52", 20, TEAL, "middle"), hand(330, 280, "Not treated: mean 48", 20, CORAL, "middle"), arrow(230, 160, 230, 132, PURPLE), hand(240, 150, "difference = 4 points", 20, PURPLE))),
  rate = svgw(520, 300, paste0(paste(vapply(1:5, function(i) { L <- c(8, 3, 10, 6, 2)[i]; e <- c(1, 0, 0, 1, 0)[i]
      sprintf('<path d="M60 %s L%s %s" stroke="%s" stroke-width="5" stroke-linecap="round"/>%s', 40 + i * 38, 60 + L * 32, 40 + i * 38, if (e) CORAL else TEAL,
        if (e) hand(66 + L * 32, 48 + i * 38, "✕", 22, CORAL) else sprintf('<circle cx="%s" cy="%s" r="6" fill="#fff" stroke="%s" stroke-width="2.5"/>', 60 + L * 32, 40 + i * 38, TEAL)) }, ""), collapse = ""),
    hand(20, 30, "each line = one patient's years of follow-up", 19, "#4d5e69"), hand(60, 270, "2 events in 8 + 3 + 10 + 6 + 2 = 29 person-years", 21), hand(60, 296, "rate = 2 ÷ 29 = 6.9 per 100 person-years", 21, TEAL))),
  km = svgw(520, 300, paste0(axes2(), stair(list(c(1, .9), c(2.2, .78), c(3.5, .66), c(5, .55), c(6.8, .47), c(8.5, .40)), TEAL),
    paste(vapply(c(1.6, 4.2, 6, 7.6, 9.2), function(x) sprintf('<path d="M%s %s l0 -10" stroke="%s" stroke-width="2.5"/>', 60 + x * 40, 230 - c(.78, .66, .55, .47, .40)[match(x, c(1.6, 4.2, 6, 7.6, 9.2))] * 180 + 5, INK), ""), collapse = ""),
    hand(250, 40, "each drop = an event", 20, TEAL), hand(330, 105, "| = censored", 20), '<path d="M60 140 L274 140 L274 230" stroke="', PURPLE, '" stroke-width="2" stroke-dasharray="6 5" fill="none"/>',
    hand(280, 175, "median: half still event-free", 19, PURPLE), hand(260, 265, "time", 20, INK, "middle"))),
  hr = svgw(520, 300, paste0(axes2(), stair(list(c(1, .85), c(2.5, .7), c(4, .55), c(6, .42), c(8, .33)), CORAL), stair(list(c(1.3, .9), c(3, .8), c(4.8, .68), c(7, .58), c(9, .5)), TEAL),
    hand(400, 75, "treated", 20, TEAL), hand(400, 160, "control", 20, CORAL),
    hand(60, 270, "at every moment: treated rate ÷ control rate", 20, PURPLE), hand(60, 294, "= the hazard ratio, e.g. 0.55", 20, PURPLE), hand(70, 30, "hazard = event rate right now, among those at risk", 17, "#4d5e69"))),
  nnthr = svgw(520, 300, paste0(axes2(), stair(list(c(2, .7), c(4, .45), c(6, .3), c(8, .2)), CORAL), stair(list(c(2.3, .82), c(4.4, .64), c(6.5, .52), c(8.6, .42)), TEAL),
    '<path d="M300 230 L300 40" stroke="', PURPLE, '" stroke-width="2" stroke-dasharray="6 5"/>', hand(306, 60, "time t", 20, PURPLE),
    sprintf('<path d="M300 %s L300 %s" stroke="%s" stroke-width="6"/>', 230 - .45 * 180, 230 - .64 * 180, PURPLE), hand(310, 120, "gain = S₀^HR − S₀", 21, PURPLE), hand(310, 150, "NNT = 1 ÷ gain", 21, PURPLE))),
  rmst = svgw(520, 300, paste0(axes2(), '<path d="M60 50 L120 50 L120 77 L200 77 L200 113 L280 113 L280 140 L360 140 L360 230 L60 230 Z" fill="', TEAL, '33" stroke="none"/>',
    stair(list(c(1.5, .85), c(3.5, .65), c(5.5, .5), c(7.5, .4), c(9.5, .32)), TEAL), '<path d="M360 40 L360 230" stroke="', PURPLE, '" stroke-width="2.5" stroke-dasharray="6 5"/>',
    hand(366, 60, "τ (horizon)", 20, PURPLE), hand(80, 200, "area = average time", 21, TEAL), hand(80, 222, "without the event, up to τ", 18, TEAL))),
  fact = svgw(520, 300, paste0(hand(20, 32, "Out of 100 people like you… (each dot = one person)", 20), paste(vapply(0:99, function(i) sprintf('<circle cx="%s" cy="%s" r="8" fill="%s"/>', 40 + (i %% 10) * 21, 62 + (i %/% 10) * 21, if (i < 16) CORAL else "#d6e2e4"), ""), collapse = ""),
    paste(vapply(0:99, function(i) sprintf('<circle cx="%s" cy="%s" r="8" fill="%s"/>', 290 + (i %% 10) * 21, 62 + (i %/% 10) * 21, if (i < 43) TEAL else "#d6e2e4"), ""), collapse = ""),
    hand(125, 292, "16 alive at 1 year", 20, CORAL, "middle"), hand(385, 292, "43 alive at 1 year", 20, TEAL, "middle"))),
  prop = svgw(520, 300, paste0(hand(20, 35, "30 of 120 patients: p = 0.25", 24), '<path d="M60 150 L470 150" stroke="#9aa9b0" stroke-width="2"/>',
    paste(vapply(c(0, .1, .2, .3, .4, .5), function(v) paste0(sprintf('<path d="M%s 145 L%s 155" stroke="%s" stroke-width="2"/>', 60 + v * 800, 60 + v * 800, INK), hand(60 + v * 800, 180, v, 18, INK, "middle")), ""), collapse = ""),
    sprintf('<path d="M%s 120 L%s 120" stroke="%s" stroke-width="6" stroke-linecap="round"/><circle cx="%s" cy="120" r="9" fill="%s"/>', 60 + .173 * 800, 60 + .327 * 800, TEAL, 60 + .25 * 800, TEAL),
    hand(60 + .25 * 800, 100, "0.17 to 0.33", 20, TEAL, "middle"), hand(20, 230, "the 95% CI: proportions the data are compatible with", 20, PURPLE), hand(20, 265, "fewer patients → a wider range", 20, "#4d5e69"))),
  cover = svgw(520, 300, paste0('<path d="M250 20 L250 280" stroke="', PURPLE, '" stroke-width="3"/>', hand(258, 290, "true value", 18, PURPLE),
    paste(vapply(1:10, function(i) { c0 <- 250 + c(-30, 20, -10, 45, -60, 5, 30, -20, 95, 10)[i]; hw <- 55; miss <- abs(c0 - 250) > hw
      sprintf('<path d="M%s %s L%s %s" stroke="%s" stroke-width="%s" stroke-linecap="round"/><circle cx="%s" cy="%s" r="5" fill="%s"/>', c0 - hw, 20 + i * 24, c0 + hw, 20 + i * 24, if (miss) CORAL else TEAL, if (miss) 5 else 3.5, c0, 20 + i * 24, if (miss) CORAL else TEAL) }, ""), collapse = ""),
    hand(372, 60, "each line =", 18), hand(372, 82, "one trial's net", 18), hand(372, 120, "about 95 in 100", 18, TEAL), hand(372, 142, "catch the truth", 18, TEAL), hand(372, 270, "this one misses", 17, CORAL))),
  sez = svgw(520, 300, paste0(hand(20, 35, "A paper prints: HR 0.545 (0.362 to 0.820)", 22), '<path d="M60 150 L470 150" stroke="#9aa9b0" stroke-width="2"/>',
    '<path d="M110 130 L410 130" stroke="', TEAL, '" stroke-width="6" stroke-linecap="round"/><circle cx="260" cy="130" r="9" fill="', TEAL, '"/>',
    paste(vapply(0:4, function(i) sprintf('<path d="M%s 160 L%s 175" stroke="%s" stroke-width="2.5"/>', 110 + i * 75, 110 + i * 75, PURPLE), ""), collapse = ""),
    hand(260, 205, "on the log scale the width is 2 × 1.96 = 3.92 SE", 20, PURPLE, "middle"), hand(260, 245, "SE = width ÷ 3.92  →  z = ln HR ÷ SE  →  p", 21, TEAL, "middle"))),
  ni = svgw(520, 300, paste0('<rect x="330" y="20" width="170" height="240" fill="', CORAL, '22"/>', '<path d="M330 20 L330 260" stroke="', CORAL, '" stroke-width="3"/>', hand(336, 40, "beyond the margin", 18, CORAL),
    '<path d="M230 20 L230 260" stroke="#9aa9b0" stroke-width="2" stroke-dasharray="6 5"/>', hand(230, 280, "1 = no difference", 18, "#4d5e69", "middle"), hand(330, 295, "margin", 18, CORAL, "middle"),
    paste(vapply(1:4, function(i) { l <- c(150, 185, 205, 345)[i]; u <- c(222, 310, 385, 470)[i]
      paste0(sprintf('<path d="M%s %s L%s %s" stroke="%s" stroke-width="5" stroke-linecap="round"/>', l, 30 + i * 50, u, 30 + i * 50, TEAL), hand(14, 37 + i * 50, c("A superior", "B non-inferior", "C inconclusive", "D inferior")[i], 17)) }, ""), collapse = "")))
)

# Theory: what it is, why, how to read it, watch out, a published example
TH <- function(what, why, read, watch, example) list(what = what, why = why, read = read, watch = watch, example = example)
THEORY <- list(
  risk = TH("Risk is the share of a group who have the event within a stated time: events ÷ everyone. Odds compare those who have it with those who do not: events ÷ non-events. Risk runs from 0 to 1; odds from 0 upwards.",
    "Every comparison of two groups with a yes/no outcome starts from these two numbers. Risk is what patients understand; odds are what logistic regression and case–control studies work with.",
    "A risk of 0.30 means 30 in every 100. Odds of 0.43 mean 43 had it for every 100 who did not. odds = risk ÷ (1 − risk); risk = odds ÷ (1 + odds).",
    "A risk always belongs to a time: “by one year”, “by the end of treatment”. Two risks over different follow-up cannot be compared. When the event is common, risk and odds are far apart.",
    "Metronomic vs cisplatin (Lancet Glob Health 2020): severe toxicity in 37 of 196 (risk 0.189, odds 0.233) against 61 of 202 (risk 0.302, odds 0.433)."),
  rr = TH("The risk ratio (RR, relative risk) is the risk in the treated group divided by the risk in the comparison group. The relative risk reduction (RRR) is 1 − RR.",
    "It says how many times more or less likely the event is with the treatment, and it travels well between populations, so meta-analyses use it.",
    "RR 1 = no difference. RR 0.63 = 63% of the risk, a 37% relative reduction. For a wanted outcome (response), above 1 favours the treatment.",
    "A ratio alone hides the size of the problem: halving a 2% risk and halving a 40% risk give the same RR but very different benefits. Report it with the risk difference.",
    "Metronomic vs cisplatin, severe toxicity: RR = 0.189 ÷ 0.302 = 0.63 (95% CI 0.44 to 0.89), a 37% relative reduction."),
  or = TH("The odds ratio (OR) is the odds in the treated group divided by the odds in the comparison group: (a × d) ÷ (b × c) from the 2 × 2 table.",
    "It is what logistic regression reports and the only ratio a case–control study can estimate, so it is everywhere in oncology papers.",
    "OR 1 = no difference. Below 1 = lower odds of the event in the treated group. When the event is rare (under about 10%), the OR is close to the RR.",
    "When the event is common, the OR sits further from 1 than the RR and overstates the change in risk if read as one. See “When the odds ratio misleads”.",
    "Metronomic vs cisplatin: OR = (37 × 141) ÷ (159 × 61) = 0.54 (0.34 to 0.86), further from 1 than the RR of 0.63 because a third of the cisplatin arm had the event."),
  rd = TH("The risk difference (RD) is the treated risk minus the comparison risk. For a harmful event, the absolute risk reduction (ARR) is the same number with the sign turned.",
    "It keeps the scale of the problem: how many more or fewer patients in every 100. It is what a patient or a health service needs to weigh benefit against harm and cost.",
    "RD 0 = no difference. RD −0.113 = 11.3 fewer events per 100 patients.",
    "The same RD can come from very different risks (52% vs 40%, or 14% vs 2%). CONSORT asks for both a relative and an absolute measure.",
    "Metronomic vs cisplatin: RD = 0.189 − 0.302 = −0.113 (−0.197 to −0.029): 11.3 fewer patients per 100 with severe toxicity."),
  nnt = TH("The number needed to treat (NNT) is how many patients must get the new treatment instead of the comparator for one more to benefit, over a stated time. It is 1 ÷ ARR. When the treatment increases a harm, the same sum gives the number needed to harm (NNH).",
    "It turns an abstract difference into a count of patients that clinicians can picture and compare between treatments.",
    "Two labels show the direction. NNTB (number needed to treat to Benefit): the new treatment lowers the risk, e.g. NNTB 9 = treat 9 patients for one fewer to have the event. NNTH (number needed to treat to Harm, also called NNH): the new treatment raises the risk, e.g. NNTH 20 = treat 20 patients for one more to have the event. The sum is the same, 1 ÷ |risk difference|; only the direction differs. For NNTB smaller is better; for NNTH larger is better.",
    "When the ARR interval crosses zero, the NNT interval does not run between two positive numbers: it runs from NNTH, through infinity, to NNTB.",
    "Metronomic vs cisplatin: NNTB = 1 ÷ 0.113 = 8.8 → 9 (5.1 to 33.9). Low-dose nivolumab trial toxicity: ARR 3.9 points (−12.0 to 19.9) → NNTH 8.3 through infinity to NNTB 5.0."),
  ormis = TH("The odds ratio and the risk ratio measure the same effect on different scales. They are linked through the comparison-group risk p₀: OR = RR (1 − p₀) ÷ (1 − RR · p₀).",
    "Readers often treat an odds ratio as if it were a risk ratio. That is safe only when the event is rare.",
    "Below a comparison risk of about 10%, OR ≈ RR. Above it, the OR is further from 1; convert it before saying how much the risk changed.",
    "Logistic regression on common outcomes (response rate, death by one year) gives odds ratios that look much larger than the change in risk.",
    "Low-dose nivolumab trial, death by one year: 83.7% vs 56.6%. RR = 0.68, but OR = 0.25. Read as a risk ratio, the OR would suggest the risk was quartered when it fell by about a third."),
  mean = TH("For a measured outcome (a quality-of-life score, haemoglobin, tumour size), the effect is the difference between the group means, with standard error √(s₁²/n₁ + s₀²/n₀).",
    "It stays in the outcome's own units, so a clinician can judge whether the size matters.",
    "0 = no difference. The standardised mean difference (SMD) divides by the pooled standard deviation, so studies on different scales can be combined; about 0.2 is small, 0.5 moderate, 0.8 large.",
    "Skewed outcomes (costs, lengths of stay) are better summarised by a difference in medians or a ratio of geometric means.",
    "If a quality-of-life score averages 52 (SD 10, 60 patients) with treatment and 48 (SD 11, 62 patients) without, the difference is 4 points (0.27 to 7.73)."),
  rate = TH("An incidence rate is the number of events divided by the total person-time at risk, for example 7 deaths per 100 person-years. The rate ratio divides one rate by another.",
    "Patients are followed for different lengths of time; person-time uses every patient's own follow-up. It is the measure for recurrent events such as admissions, and the effect measure of Poisson regression.",
    "Rate ratio 1 = no difference. Its uncertainty depends only on the number of events: SE(ln) = √(1/e₁ + 1/e₀).",
    "A rate assumes the event rate is roughly steady over time. If it changes a lot, use survival methods.",
    "Example: 123 deaths in 1,700 person-years against 168 in 1,550: rates 7.2 and 10.8 per 100 person-years, rate ratio 0.67 (0.53 to 0.84)."),
  km = TH("The Kaplan–Meier estimate gives the share of patients still without the event over time. At each event time, survival is multiplied by (1 − events ÷ number still at risk).",
    "Patients are followed for different lengths of time. Kaplan–Meier uses every patient's time, including those whose follow-up ended before the event (censored), without treating them as event-free or throwing them away.",
    "The median is the time by which half have had the event. Landmark survival is the curve's height at a named time, such as one year.",
    "The median ignores the tail of the curve and is “not reached” when fewer than half have the event. Landmark survival depends on the time chosen. Few patients at risk late on make the right-hand end unreliable.",
    "Low-dose nivolumab trial: one-year survival 16.3% vs 43.4%; median overall survival 6.7 vs 10.1 months."),
  hr = TH("The hazard is the event rate at a given moment among patients still at risk. The hazard ratio (HR) is the treated hazard divided by the comparison hazard. The Cox model estimates one HR for the whole follow-up, assuming it stays the same over time (proportional hazards).",
    "It uses all the follow-up and all the events, so it is the standard summary of a survival trial.",
    "HR 0.545 = the death rate is about 45% lower at any time. It does not mean 45% fewer patients died, and it has no time scale.",
    "If the curves cross or separate late (common with immunotherapy), one HR is a poor summary: look at the curves, landmark survival and RMST.",
    "Low-dose nivolumab trial: HR for death 0.545 (0.362 to 0.820), p = 0.0036."),
  nnthr = TH("From a hazard ratio and the comparison group's survival at time t, the treated survival is S₀(t)^HR (if hazards are proportional), and the NNT at t is 1 ÷ [S₀(t)^HR − S₀(t)] (Altman and Andersen 1999).",
    "Papers rarely report an NNT for survival outcomes; this recovers one from numbers that are always reported.",
    "The NNT belongs to the time t: an NNT at one year and at five years are different numbers.",
    "If the predicted S₁ differs from the observed one, the HR was probably not constant over time.",
    "Low-dose nivolumab trial at one year: S₀ = 0.163, HR 0.545 → S₁ = 0.372, NNT = 1 ÷ (0.372 − 0.163) = 4.8 (2.8 to 15.9). KEYNOTE-024 at six months: 10.0 (6.6 to 38.2)."),
  rmst = TH("The restricted mean survival time (RMST) is the area under the survival curve from 0 to a horizon τ: the average time without the event within τ. The difference between arms is the average time gained.",
    "It is in months, needs no proportional-hazards assumption, and is easy to explain. It is increasingly reported with the HR in immunotherapy trials.",
    "A difference of 3.7 months within 5 years = on average, patients gained 3.7 event-free months over those 5 years.",
    "The answer depends on τ, which should be chosen in advance and within the follow-up. It needs patient-level data or reconstructed curves.",
    "The low-dose nivolumab paper does not report RMST: it needs patient-level data, so it cannot be calculated from the publication alone."),
  fact = TH("A natural frequency is a count out of a fixed number of people, such as “16 out of 100”. A fact box sets benefits and harms side by side as such counts, for a named group of patients.",
    "Patients and clinicians understand counts better than percentages or ratios, and relative effects on their own make benefits look bigger than they are.",
    "Give both groups out of the same number (100 or 1,000), for the same time, with harms beside benefits.",
    "Two trials with similar hazard ratios can mean very different gains: what matters to a patient is the absolute difference.",
    "Low-dose nivolumab trial: “Out of 100 people like you, about 16 would be alive after one year with chemotherapy tablets alone, and about 43 with the low-dose immunotherapy added. Serious side effects affect about half of patients either way.”"),
  prop = TH("A 95% confidence interval for a proportion gives the range of values the data are compatible with. The simple (Wald) form is p ± 1.96 √(p(1 − p)/n); the Wilson form behaves better with small numbers.",
    "Every percentage in a trial (response rate, one-year survival) is an estimate from a sample and needs its uncertainty.",
    "More patients → narrower interval. A response rate of 25% from 120 patients is far more certain than 25% from 12.",
    "The Wald interval can go below 0 or above 1 with small groups or extreme proportions; use Wilson or exact intervals there.",
    "Question 1 of the pre-read: 30 of 120 with grade 3 neutropenia, risk 0.25 (Wilson 95% CI 0.18 to 0.33)."),
  cover = TH("A trial is one sample. A 95% confidence interval comes from a method that, if the trial were repeated many times, would contain the true effect in about 95 of every 100 repeats.",
    "It explains what the “95%” promises, and what it does not.",
    "The true value is fixed; the intervals move from trial to trial. About 5 in 100 miss.",
    "It is not a 95% chance that this particular interval holds the truth; that needs a Bayesian credible interval.",
    "Forty simulated trials of 200 patients per arm with true risks 19% and 30% (close to the metronomic vs cisplatin trial): about two intervals miss the true difference of −11 points."),
  sez = TH("A ratio and its 95% CI hold the standard error, z statistic and p-value: on the log scale the interval spans 3.92 standard errors, so SE = (ln U − ln L) ÷ 3.92, z = ln ratio ÷ SE, p = 2[1 − Φ(|z|)].",
    "It lets you check a published p-value, see whether it was one-sided, and extract SEs for meta-analysis.",
    "A 95% CI that excludes 1 ⇔ two-sided p below 0.05. Values near the estimate fit the data best; values at the limits fit about one-seventh as well.",
    "Check whether a printed p-value is one-sided: it will be half the two-sided value.",
    "Low-dose nivolumab: SE = (ln 0.820 − ln 0.362) ÷ 3.92 = 0.209, z = −2.91, p = 0.0036 as published. KEYNOTE-024: HR 0.60 (0.41 to 0.89) gives two-sided p 0.0098; the published 0.005 is one-sided."),
  ni = TH("A non-inferiority trial asks whether a new treatment is not worse than the standard by more than a margin, fixed in advance, in exchange for another gain such as lower cost or toxicity.",
    "Cheaper, simpler or less toxic treatments need not beat the standard; they need to be shown not meaningfully worse.",
    "Look at the upper limit of the HR interval: below the margin = non-inferior; also below 1 = superior; crossing the margin = inconclusive; whole interval beyond the margin = inferior.",
    "An interval that crosses 1 does not mean “equivalent”. The margin must be set before the trial and justified clinically.",
    "Metronomic vs cisplatin: margin 13 points of six-month survival; HR for death 0.773 (0.615 to 0.97), upper limit below 1, so non-inferiority was declared with fewer severe side effects.")
)
SUB <- list(risk = "How common the event is in one group", rr = "How many times larger the risk is", or = "Comparing odds instead of risks", rd = "How many more or fewer per 100",
  nnt = "Patients treated for one more to benefit (NNTB) or one more to be harmed (NNTH)", ormis = "Why an odds ratio can look bigger than it is", mean = "When the outcome is a measurement", rate = "Events per person-time of follow-up",
  km = "Survival over time, with censoring", hr = "Comparing event rates over follow-up", nnthr = "An NNT from a survival result", rmst = "Average event-free time gained",
  fact = "Results people can picture", prop = "How precise a percentage is", cover = "What “95%” really promises", sez = "Getting more out of a printed interval", ni = "Not worse by more than a margin")

theoryPanel <- function(id) { t <- THEORY[[id]]
  card <- function(icn, ttl, txt, cls) div(class = paste("tcard", cls), div(class = "tcard-h", icon(icn), span(ttl)), p(txt))
  fluidRow(column(5, div(class = "illbox", ILL[[id]]), div(class = "example", div(class = "tcard-h", icon("book-open"), span("In a published trial")), p(t$example))),
           column(7, card("lightbulb", "What it is", t$what, "c1"), card("bullseye", "Why we use it", t$why, "c2"), card("glasses", "How to read it", t$read, "c3"), card("triangle-exclamation", "Watch out", t$watch, "c4"))) }

# ---------------------------------------------------------------- calculator page
CALCS <- list(
  list("risk", "Risk and odds", "risk = events ÷ all patients &nbsp;&nbsp; odds = events ÷ non-events"),
  list("rr", "Risk ratio", "RR = p<sub>1</sub> ÷ p<sub>0</sub> &nbsp;&nbsp; RRR = 1 − RR &nbsp;&nbsp; 95% CI = exp(ln RR ± 1.96 SE)"),
  list("or", "Odds ratio", "OR = (a × d) ÷ (b × c) &nbsp;&nbsp; 95% CI = exp(ln OR ± 1.96 SE)"),
  list("rd", "Risk difference", "RD = p<sub>1</sub> − p<sub>0</sub> &nbsp;&nbsp; 95% CI = RD ± 1.96 SE"),
  list("nnt", "Number needed to treat or harm", "NNT = 1 ÷ |p<sub>0</sub> − p<sub>1</sub>| &nbsp;&nbsp; NNTB if the risk falls (benefit), NNTH if it rises (harm) &nbsp;&nbsp; CI = 1 ÷ (limits of the ARR)"),
  list("ormis", "When the odds ratio misleads", "OR = RR (1 − p<sub>0</sub>) ÷ (1 − RR · p<sub>0</sub>)"),
  list("mean", "Difference in means", "difference = x̄<sub>1</sub> − x̄<sub>0</sub> &nbsp;&nbsp; SE = √(s<sub>1</sub>²/n<sub>1</sub> + s<sub>0</sub>²/n<sub>0</sub>)"),
  list("rate", "Incidence rate and rate ratio", "rate = events ÷ person-time &nbsp;&nbsp; rate ratio CI = exp(ln RR ± 1.96 √(1/e<sub>1</sub> + 1/e<sub>0</sub>))"),
  list("km", "Survival curve, median and landmark", "S(t) = S(before) × (1 − deaths ÷ number at risk)"),
  list("hr", "Hazard ratio", "HR = h<sub>1</sub>(t) ÷ h<sub>0</sub>(t) &nbsp;&nbsp; quick check: (O<sub>1</sub>/E<sub>1</sub>) ÷ (O<sub>0</sub>/E<sub>0</sub>), SE ≈ √(1/E<sub>1</sub> + 1/E<sub>0</sub>)"),
  list("nnthr", "NNT from a hazard ratio", "S<sub>1</sub>(t) = S<sub>0</sub>(t)<sup>HR</sup> &nbsp;&nbsp; NNT(t) = 1 ÷ [S<sub>0</sub>(t)<sup>HR</sup> − S<sub>0</sub>(t)]"),
  list("rmst", "Restricted mean survival time", "RMST(τ) = area under S(t) from 0 to τ"),
  list("fact", "Natural frequencies and the fact box", "per 100 = proportion × 100, rounded to whole people"),
  list("prop", "CI for a proportion", "Wald: p ± 1.96 √(p(1 − p)/n) &nbsp;&nbsp; Wilson: (p + z²/2n ± z√(p(1 − p)/n + z²/4n²)) ÷ (1 + z²/n)"),
  list("cover", "What 95% confidence means", "an interval method is 95% if about 95 of 100 repeated trials catch the true value"),
  list("sez", "SE, z and p from a published interval", "SE = (ln U − ln L) ÷ 3.92 &nbsp;&nbsp; z = ln ratio ÷ SE &nbsp;&nbsp; p = 2[1 − Φ(|z|)]"),
  list("ni", "Non-inferiority", "non-inferior if the upper limit of the HR interval is below the margin; superior if below 1")
)
ICON <- c(risk = "percent", rr = "divide", or = "scale-balanced", rd = "minus", nnt = "users", ormis = "triangle-exclamation", mean = "ruler", rate = "hourglass-half", km = "chart-line", hr = "gauge-high", nnthr = "user-plus", rmst = "chart-area", fact = "people-group", prop = "bullseye", cover = "fish", sez = "magnifying-glass", ni = "arrows-left-right")
num <- function(id, label, step = 1) numericInput(id, label, NA, step = step)
txi <- function(id, label, ph) textInput(id, label, "", placeholder = ph)
MANUAL <- list(
  mean = fluidRow(column(6, txi("mn_el", "Group 1 name", "e.g. Treated"), num("mn_m1", "Mean", 0.1), num("mn_s1", "Standard deviation", 0.1), num("mn_n1", "Number of patients")),
                  column(6, txi("mn_cl", "Group 2 name", "e.g. Not treated"), num("mn_m0", "Mean", 0.1), num("mn_s0", "Standard deviation", 0.1), num("mn_n0", "Number of patients"))),
  rate = fluidRow(column(6, txi("ra_el", "Group 1 name", "e.g. Treated"), num("ra_e1", "Events"), num("ra_t1", "Person-years of follow-up", 0.1)),
                  column(6, txi("ra_cl", "Group 2 name", "e.g. Not treated"), num("ra_e0", "Events"), num("ra_t0", "Person-years of follow-up", 0.1))),
  hr = tagList(p(class = "small-note", "From a log-rank table in a paper: observed (O) and expected (E) deaths in each arm."),
               fluidRow(column(6, txi("hr_el", "Group 1 name", "e.g. Treated"), num("hr_o1", "Observed events O₁"), num("hr_e1", "Expected events E₁", 0.1)),
                        column(6, txi("hr_cl", "Group 2 name", "e.g. Not treated"), num("hr_o0", "Observed events O₀"), num("hr_e0", "Expected events E₀", 0.1)))),
  nnthr = fluidRow(column(4, num("nh_hr", "Hazard ratio", 0.001), num("nh_l", "Lower 95% limit", 0.001), num("nh_u", "Upper 95% limit", 0.001)),
                   column(4, num("nh_s0", "Control survival S₀ at time t (0 to 1)", 0.001), num("nh_t", "Time t (years)", 0.5)),
                   column(4, txi("nh_el", "Treated group name", "e.g. Nivolumab"), txi("nh_cl", "Control group name", "e.g. Chemotherapy"))),
  ormis = fluidRow(column(4, num("om_rr", "Risk ratio", 0.01)), column(4, num("om_p0", "Control-arm risk p₀ (0 to 1)", 0.01))),
  fact = fluidRow(column(4, txi("fa_el", "Group 1 name", "e.g. Nivolumab added")), column(4, num("fa_p1", "Group 1: % with the outcome", 0.1)),
                  column(4, txi("fa_cl", "Group 2 name", "e.g. Chemotherapy alone")), column(4, num("fa_p0", "Group 2: % with the outcome", 0.1)),
                  column(4, txi("fa_out", "The outcome, in words", "e.g. alive after one year"))),
  prop = fluidRow(column(4, num("pr_x", "Patients with the outcome")), column(4, num("pr_n", "All patients")), column(4, txi("pr_out", "The outcome", "e.g. severe neutropenia"))),
  cover = fluidRow(column(4, num("cv_p1", "True risk, group 1 (0 to 1)", 0.01)), column(4, num("cv_p0", "True risk, group 2 (0 to 1)", 0.01))),
  sez = fluidRow(column(4, num("sz_r", "Ratio (HR, RR or OR)", 0.001)), column(4, num("sz_l", "Lower 95% limit", 0.001)), column(4, num("sz_u", "Upper 95% limit", 0.001))),
  ni = fluidRow(column(4, num("ni_hr", "Hazard ratio", 0.001)), column(4, num("ni_l", "Lower 95% limit", 0.001)), column(4, num("ni_u", "Upper 95% limit", 0.001))),
  km = p("A survival curve needs every patient's follow-up time and whether the event happened, so it cannot be built from typed-in totals. Choose the colon trial or upload a CSV on “Your data”."),
  rmst = p("RMST is the area under a survival curve, which needs every patient's follow-up time and status. Choose the colon trial or upload a CSV on “Your data”.")
)
EXTRA <- list(
  rmst = sliderInput("tau", "Horizon τ (years)", 1, 8, 5, 0.5),
  cover = fluidRow(column(4, sliderInput("cv_n", "Patients per group in each trial", 20, 400, 150, 10)), column(4, br(), actionButton("cv_draw", "Draw 40 new trials", icon = icon("rotate")))),
  ni = sliderInput("margin", "Non-inferiority margin (hazard ratio)", 1.05, 1.6, 1.25, 0.01)
)
BINARY <- c("risk", "rr", "or", "rd", "nnt")
calcItem <- function(cc) {
  id <- cc[[1]]
  tabItem(id,
    div(class = "hero", div(class = "hicon", icon(ICON[[id]])), div(h1(cc[[2]]), p(SUB[[id]]))),
    tabBox(width = 12, id = paste0(id, "_tabs"),
      tabPanel(tagList(icon("book-open"), " Understand it"), div(class = "eq formula", HTML(cc[[3]])), theoryPanel(id),
               div(style = "text-align:right", actionButton(paste0(id, "_toWork"), "Work it out on data", icon = icon("arrow-right"), class = "btn-success")), value = "understand"),
      tabPanel(tagList(icon("calculator"), " Work it out"),
        div(class = "eq formula", HTML(cc[[3]])),
        if (!id %in% BINARY && !is.null(MANUAL[[id]])) conditionalPanel("input.src == 'manual'",
          box(width = 12, title = "Type in your numbers", status = "success", MANUAL[[id]],
              if (!id %in% c("km", "rmst")) actionButton(paste0(id, "_go"), "Calculate", icon = icon("calculator"), class = "btn-success"),
              span(style = "margin-left:12px;color:#a32d2d", textOutput(paste0(id, "_msg"), inline = TRUE)))),
        if (!is.null(EXTRA[[id]])) div(class = "eq", style = "font-family:inherit;font-size:16px", EXTRA[[id]]),
        uiOutput(paste0(id, "_ans")),
        stepUI(paste0(id, "_s")), value = "work")))
}

homeItem <- function() {
  card <- function(cc) div(class = "hcard", onclick = sprintf("$('a[data-value=\"%s\"]').click()", cc[[1]]), span(class = "ic", icon(ICON[[cc[[1]]]])), tags$b(cc[[2]]), span(SUB[[cc[[1]]]]))
  tabItem("home",
    div(class = "welcome", h1("Effect measures and confidence intervals"),
      p("Session 4 of Biostatistics for Oncologists. Every measure from the pre-read has its own page: first the idea, in pictures and plain words, then the calculation on real data, one step at a time."),
      div(class = "how", div(tags$b("1. Choose your data"), "The colon cancer trial, your own CSV, or numbers you type in."),
        div(tags$b("2. Understand it"), "A picture of the idea, what it is, why it is used, how to read it, and what to watch out for."),
        div(tags$b("3. Work it out"), "Press Next to see each step: what is considered, how it is calculated, what comes out."))),
    div(class = "hgroup", "Binary outcomes"), div(class = "home-grid", lapply(CALCS[1:7], card)),
    div(class = "hgroup", "Time to event"), div(class = "home-grid", lapply(CALCS[8:12], card)),
    div(class = "hgroup", "Communicating results and reading intervals"), div(class = "home-grid", lapply(CALCS[13:17], card)))
}
# ---------------------------------------------------------------- UI
ui <- dashboardPage(skin = "black",
  dashboardHeader(title = "Session 4 · effect measures", titleWidth = 300),
  dashboardSidebar(width = 300,
    sidebarMenu(id = "menu",
      menuItem("Start here", tabName = "home", icon = icon("house")),
      menuItem("Your data", tabName = "data", icon = icon("table")),
      tags$li(class = "header", "Binary outcomes"),
      lapply(CALCS[1:7], function(cc) menuItem(cc[[2]], tabName = cc[[1]], icon = icon(ICON[[cc[[1]]]]))),
      tags$li(class = "header", "Time to event"),
      lapply(CALCS[8:12], function(cc) menuItem(cc[[2]], tabName = cc[[1]], icon = icon(ICON[[cc[[1]]]]))),
      tags$li(class = "header", "Communicating and intervals"),
      lapply(CALCS[13:17], function(cc) menuItem(cc[[2]], tabName = cc[[1]], icon = icon(ICON[[cc[[1]]]])))),
    div(style = "padding:12px 16px;color:#4d5e69;font-size:13px", "Dr Atanu Bhattacharjee, University of Dundee")),
  dashboardBody(tags$head(tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=Source+Sans+3:wght@400;600;700;800&family=Caveat:wght@600;700&display=swap"), tags$style(HTML(css))),
    HTML('<svg width="0" height="0" style="position:absolute"><filter id="rough"><feTurbulence type="fractalNoise" baseFrequency="0.03" numOctaves="2" seed="3" result="n"/><feDisplacementMap in="SourceGraphic" in2="n" scale="2.2"/></filter></svg>'),
    do.call(tabItems, c(list(homeItem(),
      tabItem("data",
        div(class = "hero", div(class = "hicon", icon("table")), div(h1("Your data"), p("Choose where the numbers come from, assign each column a role, then press Calculate."))),
        fluidRow(
          box(width = 4, title = "Where the numbers come from", status = "success",
            radioButtons("src", NULL, c("Colon cancer trial (built in)" = "colon", "Upload my own CSV" = "upload", "Type in my own numbers" = "manual")),
            conditionalPanel("input.src == 'upload'", fileInput("file", "CSV file, one row per patient", accept = ".csv")),
            conditionalPanel("input.src == 'colon'",
              p(class = "small-note", "929 patients after surgery for stage B/C colon cancer, three arms (Moertel et al., N Engl J Med 1990). Two rows per patient: etype 1 = recurrence, 2 = death."),
              p(class = "small-note", "To try it: patient ID = id; group = rx (treated Lev+5FU, comparison Obs); follow-up time = time, in days; event status = status, 1 = event; keep only rows where etype equals 2 (death). The trial has no measured outcome after treatment, so leave the measured outcome empty.")),
            conditionalPanel("input.src == 'manual'", p(class = "small-note", "Type the counts for the binary measures here. Every other measure has its own boxes on its page.")),
            conditionalPanel("input.src != 'manual'", sliderInput("t", "Count events within (years)", 0.5, 8, 5, 0.5))),
          conditionalPanel("input.src != 'manual'",
            box(width = 8, title = "Choose the columns", status = "success",
              p(class = "small-note", "Work from top to bottom: choose a column first, then the value lists next to it fill with that column's values."),
              h4("Who the patient is"),
              fluidRow(column(4, selectInput("v_id", "Patient ID column", c("Choose a column" = "", names(colon))))),
              h4("Which group the patient was in"),
              fluidRow(column(4, selectInput("v_arm", "Treatment group column", c("Choose a column" = "", names(colon)))),
                       column(4, selectInput("exp", "Treated group value", c("Choose the group column first" = "")), txi("explab", "Call it", "e.g. Treated")),
                       column(4, selectInput("ctl", "Comparison group value", c("Choose the group column first" = "")), txi("ctllab", "Call it", "e.g. Not treated"))),
              h4("How long the patient was followed"),
              fluidRow(column(4, selectInput("v_time", "Follow-up time column", c("Choose a column" = "", names(colon)))),
                       column(8, radioButtons("unit", "Time is in", c("days", "months", "years"), selected = character(0), inline = TRUE))),
              h4("Whether the event happened"),
              fluidRow(column(4, selectInput("v_status", "Event status column", c("Choose a column" = "", names(colon)))),
                       column(4, selectInput("ev_val", "Value meaning the event happened", c("Choose the status column first" = ""))),
                       column(4, txi("evname", "The event, as a verb", "e.g. die"))),
              h4("A measured outcome (optional, for the difference in means)"),
              fluidRow(column(4, selectInput("v_y", "Measured outcome column", c("None" = "", names(colon)))), column(8, txi("ylab", "What it measures", "e.g. quality-of-life score"))),
              h4("Rows to keep (optional)"),
              fluidRow(column(4, selectInput("v_filter", "Keep only rows where", c("No filter" = "(none)", names(colon)))),
                       column(4, selectInput("filt_val", "equals", c("No filter chosen" = "")))))),
          conditionalPanel("input.src == 'manual'",
            box(width = 8, title = "Type in your counts (binary measures)", status = "success",
              fluidRow(column(6, txi("m_el", "Group 1 name", "e.g. Treated"), num("m_a", "Had the event"), num("m_b", "Did not have the event")),
                       column(6, txi("m_cl", "Group 2 name", "e.g. Not treated"), num("m_c", "Had the event"), num("m_d", "Did not have the event"))),
              txi("m_ev", "The event, as a verb", "e.g. die")))),
        fluidRow(box(width = 12, status = "success", actionButton("go", "Calculate", icon = icon("calculator"), class = "btn-success btn-lg"),
                     span(style = "margin-left:14px", uiOutput("msg", inline = TRUE)))),
        fluidRow(box(width = 12, title = "What the data look like", status = "success", uiOutput("data_summary"), div(style = "max-height:420px;overflow:auto", tableOutput("data_head")))))),
      lapply(CALCS, calcItem)))))

# ---------------------------------------------------------------- server
server <- function(input, output, session) {
  # ---------- open a page from a link, e.g. ...shinyapps.io/session4-effect-measures/?tab=nnt
  observe({ q <- parseQueryString(session$clientData$url_search); if (is.null(q$tab)) return()
    old <- c(ratios = "rr", or = "ormis", hazards = "hr", coverage = "cover", backcalc = "sez", noninf = "ni")
    tab <- if (q$tab %in% names(old)) old[[q$tab]] else q$tab
    if (tab %in% c("home", "data", vapply(CALCS, `[[`, "", 1))) updateTabItems(session, "menu", tab) })
  # ---------- data source, column choices
  src <- reactive({
    if (input$src == "upload") { req(input$file)
      x <- tryCatch(read.csv(input$file$datapath, check.names = FALSE, stringsAsFactors = FALSE), error = function(e) NULL)
      validate(need(!is.null(x) && ncol(x) >= 3, "The file could not be read as a CSV with at least three columns.")); return(x) }
    colon })
  vals <- function(col) { x <- src(); if (is.null(col) || !col %in% names(x)) return(character(0)); v <- unique(as.character(x[[col]])); sort(v[!is.na(v)]) }
  vlist <- function(col, first) { v <- vals(col); if (!length(v)) setNames("", first) else c(setNames("", paste0("Choose a value of ", col)), setNames(v, v)) }
  observeEvent(list(input$src, src()), { if (input$src == "manual") return(); nm <- names(src())
    for (id in c("v_id", "v_arm", "v_time", "v_status")) updateSelectInput(session, id, choices = c("Choose a column" = "", nm), selected = "")
    updateSelectInput(session, "v_y", choices = c("None" = "", nm), selected = "")
    updateSelectInput(session, "v_filter", choices = c("No filter" = "(none)", nm), selected = "(none)") }, ignoreInit = TRUE)
  observeEvent(list(src(), input$v_arm), { v <- vlist(input$v_arm, "Choose the group column first")
    updateSelectInput(session, "exp", choices = v, selected = ""); updateSelectInput(session, "ctl", choices = v, selected = "") }, ignoreNULL = FALSE)
  observeEvent(list(src(), input$v_status), updateSelectInput(session, "ev_val", choices = vlist(input$v_status, "Choose the status column first"), selected = ""), ignoreNULL = FALSE)
  observeEvent(list(src(), input$v_filter), { v <- if (identical(input$v_filter, "(none)")) c("No filter chosen" = "") else vlist(input$v_filter, "Choose a column first")
    updateSelectInput(session, "filt_val", choices = v, selected = "") }, ignoreNULL = FALSE)

  # ---------- Calculate on the data page
  store <- reactiveVal(NULL); msg <- reactiveVal("")
  missing_fields <- function() {
    if (input$src == "manual") { m <- c(); if (!nzchar(input$m_el)) m <- c(m, "group 1 name"); if (!nzchar(input$m_cl)) m <- c(m, "group 2 name")
      if (any(is.na(c(input$m_a, input$m_b, input$m_c, input$m_d)))) m <- c(m, "all four counts"); if (!nzchar(input$m_ev)) m <- c(m, "the event"); return(m) }
    if (input$src == "upload" && is.null(input$file)) return("a CSV file")
    lab <- c(v_id = "patient ID column", v_arm = "treatment group column", exp = "treated group value", ctl = "comparison group value",
             v_time = "follow-up time column", v_status = "event status column", ev_val = "value meaning the event happened")
    m <- unname(lab[!vapply(names(lab), function(k) nzchar(input[[k]] %||% ""), TRUE)])
    if (is.null(input$unit)) m <- c(m, "time unit")
    if (!nzchar(input$explab)) m <- c(m, "name of the treated group"); if (!nzchar(input$ctllab)) m <- c(m, "name of the comparison group")
    if (!nzchar(input$evname)) m <- c(m, "the event")
    if (!identical(input$v_filter, "(none)") && !nzchar(input$filt_val %||% "")) m <- c(m, "filter value")
    if (nzchar(input$v_y %||% "") && !nzchar(input$ylab)) m <- c(m, "what the measured outcome measures")
    m }
  observeEvent(input$go, {
    m <- missing_fields(); if (length(m)) { msg(paste("Still to choose:", paste(m, collapse = ", "))); store(NULL); return() }
    if (input$src == "manual") {
      if (any(c(input$m_a, input$m_b, input$m_c, input$m_d) < 0)) { msg("Counts cannot be negative."); return() }
      store(list(a = input$m_a, b = input$m_b, c = input$m_c, d = input$m_d, E = input$m_el, C = input$m_cl, ev = input$m_ev, t = NA, P = NULL))
    } else {
      if (input$exp == input$ctl) { msg("The treated and comparison values must differ."); store(NULL); return() }
      x <- src(); if (!identical(input$v_filter, "(none)")) x <- x[as.character(x[[input$v_filter]]) == input$filt_val, ]
      x <- x[as.character(x[[input$v_arm]]) %in% c(input$exp, input$ctl), ]
      dv <- switch(input$unit, days = 365.25, months = 12, years = 1)
      P <- data.frame(id = x[[input$v_id]], g = ifelse(as.character(x[[input$v_arm]]) == input$exp, 1, 0),
                      years = suppressWarnings(as.numeric(x[[input$v_time]])) / dv, st = as.integer(as.character(x[[input$v_status]]) == input$ev_val),
                      y = if (nzchar(input$v_y %||% "")) suppressWarnings(as.numeric(x[[input$v_y]])) else NA_real_)
      P <- P[!is.na(P$years), ]
      if (nrow(P) < 4 || sum(P$st) < 2) { msg("Too few patients or events with these choices: check the columns and the value meaning the event happened."); store(NULL); return() }
      P$event <- P$st == 1 & P$years <= input$t; P$known <- P$event | P$years >= input$t
      k <- P[P$known, ]
      store(list(a = sum(k$event & k$g == 1), b = sum(!k$event & k$g == 1), c = sum(k$event & k$g == 0), d = sum(!k$event & k$g == 0),
                 E = input$explab, C = input$ctllab, ev = input$evname, t = input$t, P = P, ylab = input$ylab, hasy = nzchar(input$v_y %||% "")))
    }
    msg(""); updateTabItems(session, "menu", "risk")
  })
  observeEvent(list(input$src, input$file), store(NULL))
  output$msg <- renderUI(if (nzchar(msg())) span(style = "color:#a32d2d;font-size:16px", msg()))
  output$data_summary <- renderUI({ if (input$src == "manual") return(p("You type in your numbers, so there are no patient rows."))
    x <- src(); p(sprintf("%d rows and %d columns. The first 25 rows, as they are in the file:", nrow(x), ncol(x))) })
  output$data_head <- renderTable({ if (input$src == "manual") return(NULL); x <- head(src(), 25)
    for (v in names(x)) if (is.numeric(x[[v]]) && all(is.na(x[[v]]) | x[[v]] == round(x[[v]]))) x[[v]] <- as.integer(x[[v]]); x }, digits = 2)

  lapply(CALCS, function(cc) { id <- cc[[1]]; observeEvent(input[[paste0(id, "_toWork")]], updateTabsetPanel(session, paste0(id, "_tabs"), selected = "work")) })
  # ---------- shared pieces
  waitmsg <- function(txt = "Choose your data on “Your data” and press Calculate.") list(st("Waiting for your data", txt))
  ans <- function(...) div(class = "answer", HTML(paste0(...)))
  D <- reactive(store())
  hasP <- reactive(!is.null(D()) && !is.null(D()$P))
  by <- function(d) if (is.na(d$t)) "" else sprintf(" within %s years", d$t)

  bin_pre <- function(d) {
    s <- list(); perc <- (d$a + d$b + d$c + d$d) > 60
    if (!is.null(d$P)) { P <- d$P; h <- head(P, 20)
      s[[1]] <- st("The raw data", sprintf("Each row is one patient: the group, how long they were followed, and whether the event had happened by their last visit. First 20 of %d patients:", nrow(P)),
        body = htab(data.frame(Patient = esc(h$id), Group = ifelse(h$g == 1, esc(d$E), esc(d$C)), `Years followed` = fmt(h$years), `At last visit` = ifelse(h$st == 1, "had the event", "no event"), check.names = FALSE)))
      s[[2]] <- st("Ask one question of every patient", sprintf("A risk or odds needs a yes-or-no answer over a fixed time. The question: <b>did the patient %s%s?</b> A patient followed for less than %s years without the event has no answer yet and is left out (%d patients).", esc(d$ev), by(d), d$t, sum(!P$known)),
        body = htab(data.frame(Patient = esc(h$id), Group = ifelse(h$g == 1, esc(d$E), esc(d$C)), `Years followed` = fmt(h$years),
          Answer = ifelse(!h$known, "unknown, left out", ifelse(h$event, "<span class='yes'>yes</span>", ifelse(h$st == 1, "<span class='no'>no</span> (event came later)", "<span class='no'>no</span>"))), check.names = FALSE)))
      s[[3]] <- st("Sort the patients into the two groups", sprintf("Orange = did %s%s (yes). Blue = did not (no).%s", esc(d$ev), by(d), if (perc) " There are many patients, so each group is drawn as 100 people in the same proportions." else ""),
        body = fluidRow(column(6, h4(d$E), people(d$a, d$b, perc)), column(6, h4(d$C), people(d$c, d$d, perc))))
    }
    c(s, list(st("Count them in a 2 × 2 table", "Count the yes and no answers in each group. The four cells are called a, b, c and d.",
      body = HTML(sprintf('<table class="table" style="max-width:620px;font-size:18px"><tr><th></th><th>Had the event</th><th>Did not</th><th>Total</th></tr><tr><td>%s</td><td class="yes">a = %d</td><td class="no">b = %d</td><td>n₁ = %d</td></tr><tr><td>%s</td><td class="yes">c = %d</td><td class="no">d = %d</td><td>n₀ = %d</td></tr></table>',
        esc(d$E), d$a, d$b, d$a + d$b, esc(d$C), d$c, d$d, d$c + d$d)))))
  }
  binok <- function(d) !is.null(d) && all(c(d$a + d$b, d$c + d$d) > 0)
  risks <- function(d) { n1 <- d$a + d$b; n0 <- d$c + d$d; list(n1 = n1, n0 = n0, p1 = d$a / n1, p0 = d$c / n0) }
  risk_step <- function(d) { r <- risks(d); st("Risk in each group", "Risk = the share of the group who had the event.",
    eqb(sprintf("%s: p₁ = a ÷ n₁ = %d ÷ %d = <b>%s</b> → %s in every 100", esc(d$E), d$a, r$n1, fmt(r$p1, 3), fmt(100 * r$p1, 1)),
        sprintf("%s: p₀ = c ÷ n₀ = %d ÷ %d = <b>%s</b> → %s in every 100", esc(d$C), d$c, r$n0, fmt(r$p0, 3), fmt(100 * r$p0, 1)))) }
  odds_step <- function(d) st("Odds in each group", "Odds = how many had the event for each one who did not.",
    eqb(sprintf("%s: odds = a ÷ b = %d ÷ %d = <b>%s</b> → for every 100 who did not, %s did", esc(d$E), d$a, d$b, fmt(d$a / d$b), round(100 * d$a / d$b)),
        sprintf("%s: odds = c ÷ d = %d ÷ %d = <b>%s</b> → for every 100 who did not, %s did", esc(d$C), d$c, d$d, fmt(d$c / d$d), round(100 * d$c / d$d))))
  scaleplot <- function(est, l, u, xlab = "Ratio (log scale), line = 95% CI", ref = 1, log = TRUE, extra = NULL) function() {
    lim <- if (log) range(c(0.25, 4, l, u)) else range(c(l, u, ref)) + c(-0.05, 0.05)
    g <- ggplot() + geom_vline(xintercept = ref, colour = GREY, linewidth = 1) +
      geom_segment(aes(x = l, xend = u, y = 0, yend = 0), colour = TEAL, linewidth = 2) + geom_point(aes(x = est, y = 0), colour = TEAL, size = 6) +
      annotate("text", x = ref, y = 0.9, label = paste(ref, "= no difference"), colour = "#4d5e69", size = 4.5) + scale_y_continuous(limits = c(-1, 1.2)) +
      labs(x = xlab, y = NULL) + theme_minimal(base_size = 15) + theme(axis.text.y = element_blank(), panel.grid = element_blank(), axis.line.x = element_line(colour = GREY))
    if (!is.null(extra)) g <- g + extra
    if (log) g + scale_x_log10(limits = lim) else g + scale_x_continuous(limits = lim) }
  register <- function(id, steps, answer) { stepServer(paste0(id, "_s"), steps); output[[paste0(id, "_ans")]] <- renderUI(answer()) }
  manual_val <- function(id, fields, check = NULL) {
    v <- reactiveVal(NULL); output[[paste0(id, "_msg")]] <- renderText(attr(v(), "msg") %||% "")
    observeEvent(input[[paste0(id, "_go")]], {
      vals <- lapply(fields, function(f) input[[f]]); names(vals) <- fields
      miss <- vapply(vals, function(x) is.null(x) || (is.numeric(x) && is.na(x)) || (is.character(x) && !nzchar(x)), TRUE)
      if (any(miss)) { v(structure(list(), msg = "Fill in every box first.")); return() }
      if (!is.null(check)) { e <- check(vals); if (!is.null(e)) { v(structure(list(), msg = e)); return() } }
      v(vals) })
    observeEvent(input$src, v(NULL))
    reactive({ x <- v(); if (is.null(x) || !length(x)) NULL else x }) }

  # ---------- pattern shared by every calculator:
  # raw data -> prepare -> picture -> count or summarise -> estimate -> standard error -> 95% CI -> what it means
  raw_step <- function(P, d, extra = NULL, n = 20) { h <- head(P, n)
    df <- data.frame(Patient = esc(h$id), Group = ifelse(h$g == 1, esc(d$E), esc(d$C)), `Years followed` = fmt(h$years), `At last visit` = ifelse(h$st == 1, "had the event", "no event"), check.names = FALSE)
    if (!is.null(extra)) df <- cbind(df, extra(h))
    st("The raw data", sprintf("Each row is one patient, as recorded: the group, how long they were followed, and whether the event (%s) had happened by their last visit. First %d of %d patients:", esc(d$ev), nrow(h), nrow(P)), body = htab(df)) }
  follow_plot <- function(P, d, t = NULL) function() { h <- do.call(rbind, lapply(split(P, P$g), head, 15)); h$row <- seq_len(nrow(h)); h$grp <- ifelse(h$g == 1, d$E, d$C)
    g <- ggplot(h, aes(y = row)) + geom_segment(aes(x = 0, xend = years, yend = row, colour = grp), linewidth = 1.4) +
      geom_point(data = subset(h, st == 1), aes(x = years), shape = 4, size = 4, stroke = 1.8) + geom_point(data = subset(h, st == 0), aes(x = years), shape = 21, size = 3.2, fill = "white") +
      scale_colour_manual(values = setNames(c(CORAL, TEAL), c(d$C, d$E)), name = NULL) + labs(x = "Years from the start of the study", y = "Patient") + theme_s4
    if (!is.null(t)) g <- g + geom_vline(xintercept = t, linetype = 2, colour = PURPLE); g }
  picture_step <- function(P, d, t = NULL, txt = NULL) st("See the follow-up", txt %||% "Each line is one patient's time in the study: a cross marks the event, an open circle the end of follow-up without it (censored). 15 patients per group.", plot = follow_plot(P, d, t), h = 420)
  se_step <- function(txt, ...) st("How sure can we be? First, the standard error", txt, eqb(...))
  ci_step <- function(txt, eq, plot) st("The 95% confidence interval", txt, eq, plot = plot, h = 150)
  meaning <- function(...) st("What it means", NULL, NULL, body = div(class = "meaning", HTML(paste0("<p>", c(...), "</p>", collapse = ""))))
  ratio_read <- function(est, l, u, what, E, C, lower_is = "fewer events") c(
    sprintf("<b>%s %s.</b> %s", what, fmt(est), if (est < 1) sprintf("For %s it is %s%% of the value for %s: %s.", E, round(100 * est), C, lower_is) else sprintf("For %s it is %s times the value for %s.", E, fmt(est), C)),
    if (u < 1) "The whole 95% interval is below 1, so the data point to a real reduction." else if (l > 1) "The whole 95% interval is above 1, so the data point to a real increase." else "The 95% interval includes 1, so these data cannot tell a benefit from a harm; more patients or events would narrow it.",
    sprintf("The interval runs from %s to %s: the smallest effect still compatible with the data is the limit nearest 1.", fmt(l), fmt(u)))

  # ---------- 1 risk and odds
  register("risk", reactive({ d <- D(); if (!binok(d)) return(waitmsg()); r <- risks(d)
    se1 <- sqrt(r$p1 * (1 - r$p1) / r$n1); se0 <- sqrt(r$p0 * (1 - r$p0) / r$n0)
    c(bin_pre(d), list(risk_step(d), odds_step(d),
      se_step("Each risk is an estimate from a sample, so it has a standard error.", sprintf("%s: SE = √(p₁(1 − p₁)/n₁) = √(%s × %s ÷ %d) = <b>%s</b>", esc(d$E), fmt(r$p1, 3), fmt(1 - r$p1, 3), r$n1, fmt(se1, 4)), sprintf("%s: SE = √(p₀(1 − p₀)/n₀) = √(%s × %s ÷ %d) = <b>%s</b>", esc(d$C), fmt(r$p0, 3), fmt(1 - r$p0, 3), r$n0, fmt(se0, 4))),
      ci_step("Risk ± 1.96 standard errors.", eqb(sprintf("%s: %s ± 1.96 × %s = <b>%s to %s</b>", esc(d$E), fmt(r$p1, 3), fmt(se1, 4), fmt(r$p1 - 1.96 * se1, 3), fmt(r$p1 + 1.96 * se1, 3)), sprintf("%s: %s ± 1.96 × %s = <b>%s to %s</b>", esc(d$C), fmt(r$p0, 3), fmt(se0, 4), fmt(r$p0 - 1.96 * se0, 3), fmt(r$p0 + 1.96 * se0, 3))),
        function() ggplot(data.frame(g = c(d$C, d$E), e = c(r$p0, r$p1), l = c(r$p0 - 1.96 * se0, r$p1 - 1.96 * se1), u = c(r$p0 + 1.96 * se0, r$p1 + 1.96 * se1)), aes(y = g, x = e, colour = g)) +
          geom_errorbarh(aes(xmin = l, xmax = u), height = 0, linewidth = 2) + geom_point(size = 5) + scale_colour_manual(values = setNames(c(CORAL, TEAL), c(d$C, d$E)), guide = "none") +
          scale_x_continuous(labels = function(x) paste0(round(100 * x), "%")) + labs(x = "Risk, line = 95% CI", y = NULL) + theme_s4),
      st("Risk and odds side by side", "Both share the same top number (the events). Risk divides by everyone; odds divide by those without the event. Rare events: close. Common events: far apart.",
        eqb(sprintf("odds = risk ÷ (1 − risk) = %s ÷ %s = %s", fmt(r$p1, 3), fmt(1 - r$p1, 3), fmt(r$p1 / (1 - r$p1)))),
        plot = function() { p <- seq(0.01, 0.9, 0.01)
          ggplot() + geom_line(aes(p, p / (1 - p)), colour = CORAL, linewidth = 1.3) + geom_line(aes(p, p), colour = TEAL, linewidth = 1.3) +
            geom_point(aes(c(r$p1, r$p0), c(r$p1, r$p0) / (1 - c(r$p1, r$p0))), colour = CORAL, size = 4) +
            annotate("text", x = 0.75, y = 0.55, label = "risk", colour = TEAL, size = 5) + annotate("text", x = 0.62, y = 2.6, label = "odds", colour = CORAL, size = 5) +
            labs(x = "Risk", y = "Value") + coord_cartesian(ylim = c(0, 5)) + theme_s4 }),
      meaning(sprintf("<b>%s:</b> %s in every 100 patients did %s%s (risk %s); for every 100 who did not, %s did (odds %s).", esc(d$E), fmt(100 * r$p1, 1), esc(d$ev), by(d), fmt(r$p1, 3), round(100 * d$a / d$b), fmt(d$a / d$b)),
              sprintf("<b>%s:</b> %s in every 100 (risk %s); odds %s.", esc(d$C), fmt(100 * r$p0, 1), fmt(r$p0, 3), fmt(d$c / d$d)),
              "To compare the two groups, go on to the risk ratio, odds ratio or risk difference.")))
  }), reactive({ d <- D(); if (!binok(d)) return(div(class = "wait", "Choose your data on “Your data” and press Calculate.")); r <- risks(d)
      ans(sprintf("%s: risk <b>%s</b>, odds <b>%s</b> &nbsp;·&nbsp; %s: risk <b>%s</b>, odds <b>%s</b>", esc(d$E), fmt(r$p1, 3), fmt(d$a / d$b), esc(d$C), fmt(r$p0, 3), fmt(d$c / d$d))) }))

  # ---------- 2 risk ratio
  rrv <- function(d) { r <- risks(d); rr <- r$p1 / r$p0; se <- sqrt(1 / d$a - 1 / r$n1 + 1 / d$c - 1 / r$n0); c(rr = rr, se = se, l = exp(log(rr) - 1.96 * se), u = exp(log(rr) + 1.96 * se)) }
  register("rr", reactive({ d <- D(); if (!binok(d)) return(waitmsg()); if (d$a == 0 || d$c == 0) return(list(st("Not possible", "A risk ratio needs at least one event in each group.")))
    r <- risks(d); v <- rrv(d)
    c(bin_pre(d), list(risk_step(d),
      st("Divide one risk by the other", "The risk ratio says how many times larger the risk is in the first group.",
        eqb(sprintf("RR = p₁ ÷ p₀ = %s ÷ %s = <span class='big'>%s</span>", fmt(r$p1, 3), fmt(r$p0, 3), fmt(v["rr"])), sprintf("relative risk reduction = 1 − RR = %s, or %s%%", fmt(1 - v["rr"]), fmt(100 * (1 - v["rr"]), 1)))),
      se_step("Ratios are lopsided, so the uncertainty is worked out on the log scale.", sprintf("ln RR = ln %s = %s", fmt(v["rr"], 3), fmt(log(v["rr"]), 3)), sprintf("SE = √(1/a − 1/n₁ + 1/c − 1/n₀) = √(1/%d − 1/%d + 1/%d − 1/%d) = <b>%s</b>", d$a, r$n1, d$c, r$n0, fmt(v["se"], 3))),
      ci_step("Go 1.96 standard errors either side on the log scale, then come back with exp().", eqb(sprintf("lower = exp(%s − 1.96 × %s) = <b>%s</b>", fmt(log(v["rr"]), 3), fmt(v["se"], 3), fmt(v["l"])), sprintf("upper = exp(%s + 1.96 × %s) = <b>%s</b>", fmt(log(v["rr"]), 3), fmt(v["se"], 3), fmt(v["u"]))), scaleplot(v["rr"], v["l"], v["u"])),
      meaning(ratio_read(v["rr"], v["l"], v["u"], "Risk ratio", esc(d$E), esc(d$C), sprintf("a %s%% relative reduction", round(100 * (1 - v["rr"])))),
              sprintf("In absolute terms that is %s in 100 against %s in 100: see the risk difference.", fmt(100 * r$p1, 1), fmt(100 * r$p0, 1)))))
  }), reactive({ d <- D(); if (!binok(d) || d$a == 0 || d$c == 0) return(div(class = "wait", "Choose your data on “Your data” and press Calculate.")); v <- rrv(d)
      ans(sprintf("Risk ratio <b>%s</b> (95%% CI %s to %s); relative risk reduction %s%%", fmt(v["rr"]), fmt(v["l"]), fmt(v["u"]), fmt(100 * (1 - v["rr"]), 1))) }))

  # ---------- 3 odds ratio
  orv <- function(d) { or <- (d$a * d$d) / (d$b * d$c); se <- sqrt(1 / d$a + 1 / d$b + 1 / d$c + 1 / d$d); c(or = or, se = se, l = exp(log(or) - 1.96 * se), u = exp(log(or) + 1.96 * se)) }
  okor <- function(d) binok(d) && all(c(d$a, d$b, d$c, d$d) > 0)
  register("or", reactive({ d <- D(); if (!binok(d)) return(waitmsg()); if (!okor(d)) return(list(st("Not possible", "An odds ratio needs every cell of the 2 × 2 table above 0.")))
    v <- orv(d); r <- risks(d)
    c(bin_pre(d), list(odds_step(d),
      st("Divide one odds by the other", "The odds ratio compares the odds of the event in the two groups. 1 would mean no difference.",
        eqb(sprintf("OR = %s ÷ %s = (a × d) ÷ (b × c) = (%d × %d) ÷ (%d × %d) = <span class='big'>%s</span>", fmt(d$a / d$b), fmt(d$c / d$d), d$a, d$d, d$b, d$c, fmt(v["or"])))),
      se_step("Like every ratio, the odds ratio is handled on the log scale; all four cells count.", sprintf("ln OR = ln %s = %s", fmt(v["or"]), fmt(log(v["or"]), 3)), sprintf("SE = √(1/a + 1/b + 1/c + 1/d) = √(1/%d + 1/%d + 1/%d + 1/%d) = <b>%s</b>", d$a, d$b, d$c, d$d, fmt(v["se"], 3))),
      ci_step("1.96 standard errors either side on the log scale, then back with exp().", eqb(sprintf("lower = exp(%s − 1.96 × %s) = <b>%s</b>", fmt(log(v["or"]), 3), fmt(v["se"], 3), fmt(v["l"])), sprintf("upper = exp(%s + 1.96 × %s) = <b>%s</b>", fmt(log(v["or"]), 3), fmt(v["se"], 3), fmt(v["u"]))), scaleplot(v["or"], v["l"], v["u"])),
      meaning(ratio_read(v["or"], v["l"], v["u"], "Odds ratio", esc(d$E), esc(d$C), "lower odds of the event"),
              sprintf("The comparison risk is %s%%. %s", round(100 * r$p0), if (r$p0 < 0.1) "The event is rare, so the OR can be read as a risk ratio." else sprintf("The event is common, so the OR (%s) is further from 1 than the risk ratio (%s): do not read it as a risk ratio.", fmt(v["or"]), fmt(r$p1 / r$p0))))))
  }), reactive({ d <- D(); if (!okor(d)) return(div(class = "wait", "Choose your data on “Your data” and press Calculate.")); v <- orv(d)
      ans(sprintf("Odds ratio <b>%s</b> (95%% CI %s to %s)", fmt(v["or"]), fmt(v["l"]), fmt(v["u"]))) }))

  # ---------- 4 risk difference
  rdv <- function(d) { r <- risks(d); rd <- r$p1 - r$p0; se <- sqrt(r$p1 * (1 - r$p1) / r$n1 + r$p0 * (1 - r$p0) / r$n0); c(rd = rd, se = se, l = rd - 1.96 * se, u = rd + 1.96 * se) }
  register("rd", reactive({ d <- D(); if (!binok(d)) return(waitmsg()); r <- risks(d); v <- rdv(d)
    c(bin_pre(d), list(risk_step(d),
      st("Subtract one risk from the other", "The risk difference keeps the scale: how many more or fewer per 100 patients.",
        eqb(sprintf("RD = p₁ − p₀ = %s − %s = <span class='big'>%s</span>", fmt(r$p1, 3), fmt(r$p0, 3), fmt(v["rd"], 3)), sprintf("= %s %s per 100 patients in %s", fmt(abs(100 * v["rd"]), 1), if (v["rd"] < 0) "fewer" else "more", esc(d$E)))),
      se_step("For a difference, the standard error adds the uncertainty of the two risks; no logs are needed.", sprintf("SE = √(p₁(1 − p₁)/n₁ + p₀(1 − p₀)/n₀) = √(%s × %s ÷ %d + %s × %s ÷ %d) = <b>%s</b>", fmt(r$p1, 3), fmt(1 - r$p1, 3), r$n1, fmt(r$p0, 3), fmt(1 - r$p0, 3), r$n0, fmt(v["se"], 3))),
      ci_step("The difference ± 1.96 standard errors.", eqb(sprintf("lower = %s − 1.96 × %s = <b>%s</b>", fmt(v["rd"], 3), fmt(v["se"], 3), fmt(v["l"], 3)), sprintf("upper = %s + 1.96 × %s = <b>%s</b>", fmt(v["rd"], 3), fmt(v["se"], 3), fmt(v["u"], 3))),
        scaleplot(v["rd"], v["l"], v["u"], "Risk difference, line = 95% CI", ref = 0, log = FALSE)),
      meaning(sprintf("<b>Risk difference %s:</b> %s %s patients in every 100 did %s with %s.", fmt(v["rd"], 3), fmt(abs(100 * v["rd"]), 1), if (v["rd"] < 0) "fewer" else "more", esc(d$ev), esc(d$E)),
              if (v["u"] < 0) "The whole interval is below 0: the data point to fewer events." else if (v["l"] > 0) "The whole interval is above 0: the data point to more events." else "The interval includes 0: these data cannot tell a benefit from a harm.",
              sprintf("The same risk ratio (%s) with a comparison risk of 3%% would mean only %s per 100 fewer: the difference shows the size of the problem.", fmt(r$p1 / r$p0), fmt(abs(100 * 0.03 * (r$p1 / r$p0 - 1)), 1)))))
  }), reactive({ d <- D(); if (!binok(d)) return(div(class = "wait", "Choose your data on “Your data” and press Calculate.")); v <- rdv(d)
      ans(sprintf("Risk difference <b>%s</b> (95%% CI %s to %s): %s per 100", fmt(v["rd"], 3), fmt(v["l"], 3), fmt(v["u"], 3), fmt(100 * v["rd"], 1))) }))

  # ---------- 5 NNT
  nntv <- function(d) { v <- rdv(d); arr <- -v["rd"]; lo <- -v["u"]; hi <- -v["l"]
    ci <- if (lo > 0) sprintf("NNTB %s to %s", fmt(1 / hi, 1), fmt(1 / lo, 1)) else if (hi < 0) sprintf("NNTH %s to %s", fmt(-1 / lo, 1), fmt(-1 / hi, 1)) else sprintf("NNTH %s to infinity to NNTB %s", fmt(-1 / lo, 1), fmt(1 / hi, 1))
    list(arr = arr, lo = lo, hi = hi, k = ceiling(1 / abs(arr)), lab = if (arr > 0) "NNTB" else "NNTH", ci = ci, se = v["se"]) }
  register("nnt", reactive({ d <- D(); if (!binok(d)) return(waitmsg()); r <- risks(d); n <- nntv(d)
    if (n$arr == 0) return(list(st("No difference", "The two risks are equal, so no number of patients treated changes the count of events.")))
    c(bin_pre(d), list(risk_step(d),
      st("The absolute risk reduction", "For a harmful event: the comparison risk minus the treated risk. Positive means fewer events with treatment.",
        eqb(sprintf("ARR = p₀ − p₁ = %s − %s = <span class='big'>%s</span>", fmt(r$p0, 3), fmt(r$p1, 3), fmt(n$arr, 3)))),
      st("Benefit or harm: NNTB or NNTH?", "The number needed to treat has two names, depending on the direction of the difference.",
        body = tagList(htab(data.frame(Label = c("<b>NNTB</b>: number needed to treat to <b>benefit</b>", "<b>NNTH</b>: number needed to treat to <b>harm</b>"),
            `When` = c("the new treatment <b>lowers</b> the risk of the event (ARR above 0)", "the new treatment <b>raises</b> the risk of the event (ARR below 0)"),
            `Reads as` = c("treat this many for one <b>fewer</b> patient with the event", "treat this many for one <b>more</b> patient with the event"),
            Better = c("smaller", "larger"), check.names = FALSE)),
          div(class = "eq", HTML(sprintf("Here ARR = %s, which is %s 0 → this is an <b>%s</b>.", fmt(n$arr, 3), if (n$arr > 0) "above" else "below", if (n$arr > 0) "NNTB (benefit)" else "NNTH (harm)"))))),
      se_step("The ARR has the same standard error as the risk difference.", sprintf("SE = √(p₁(1 − p₁)/n₁ + p₀(1 − p₀)/n₀) = <b>%s</b>", fmt(n$se, 3)), sprintf("95%% CI for the ARR = %s ± 1.96 × %s = %s to %s", fmt(n$arr, 3), fmt(n$se, 3), fmt(n$lo, 3), fmt(n$hi, 3))),
      st("Turn it into a number of patients", "One over the absolute risk reduction, rounded up to a whole patient.",
        eqb(sprintf("NNT = 1 ÷ %s = %s → <span class='big'>%s %d</span>", fmt(abs(n$arr), 3), fmt(1 / abs(n$arr), 1), n$lab, n$k))),
      ci_step("Turn each limit of the ARR upside down. If the ARR interval crosses zero, the NNT interval runs from harm, through infinity, to benefit.",
        eqb(sprintf("1 ÷ %s = %s &nbsp;&nbsp; 1 ÷ %s = %s", fmt(n$hi, 3), fmt(1 / n$hi, 1), fmt(n$lo, 3), fmt(1 / n$lo, 1)), sprintf("<b>%s</b>", n$ci)),
        function() { br <- c(-0.25, -0.125, -0.05, 0, 0.05, 0.125, 0.25)
          ggplot() + geom_vline(xintercept = 0, colour = GREY) + geom_segment(aes(x = max(n$lo, -0.3), xend = min(n$hi, 0.3), y = 0, yend = 0), colour = TEAL, linewidth = 2) +
            geom_point(aes(x = n$arr, y = 0), colour = TEAL, size = 6) + scale_x_continuous(limits = c(-0.3, 0.3), breaks = br, labels = c("NNTH 4", "NNTH 8", "NNTH 20", "∞", "NNTB 20", "NNTB 8", "NNTB 4")) +
            annotate("text", x = -0.15, y = 0.8, label = "treatment harms", colour = CORAL, size = 4.5) + annotate("text", x = 0.15, y = 0.8, label = "treatment benefits", colour = TEAL, size = 4.5) +
            scale_y_continuous(limits = c(-1, 1.2)) + labs(x = "Absolute risk reduction, shown as NNT", y = NULL) + theme_minimal(base_size = 15) + theme(axis.text.y = element_blank(), panel.grid = element_blank()) }),
      meaning(sprintf("<b>%s %d:</b> treat %d patients with %s instead of %s%s for one %s patient to %s.", n$lab, n$k, n$k, esc(d$E), esc(d$C), by(d), if (n$arr > 0) "fewer" else "more", esc(d$ev)),
              sprintf("95%% CI: %s.%s", n$ci, if (n$lo < 0 && n$hi > 0) " The interval runs from NNTH (harm) through infinity (no difference) to NNTB (benefit): the data are compatible with either." else ""),
              "NNTB = number needed to treat to benefit (one fewer event); NNTH = number needed to treat to harm (one more event). Same sum, opposite direction.",
              "An NNT always carries three things: the comparison, the time, and the outcome.")))
  }), reactive({ d <- D(); if (!binok(d)) return(div(class = "wait", "Choose your data on “Your data” and press Calculate.")); n <- nntv(d); if (n$arr == 0) return(NULL)
      ans(sprintf("<b>%s %d</b> (95%% CI %s) &nbsp;·&nbsp; %s", n$lab, n$k, n$ci, if (n$arr > 0) "NNTB = number needed to treat to benefit: one fewer patient with the event" else "NNTH = number needed to treat to harm: one more patient with the event")) }))

  # ---------- 6 when the OR misleads
  om_man <- manual_val("ormis", c("om_rr", "om_p0"), function(v) if (v$om_rr <= 0 || v$om_p0 <= 0 || v$om_p0 >= 1 || v$om_rr * v$om_p0 >= 1) "Use RR above 0 and a risk between 0 and 1, with RR × risk below 1.")
  orcurve <- function(rr, p0) function() { p <- seq(0.01, min(0.97, 0.99 / rr), length.out = 200)
    ggplot() + geom_hline(yintercept = rr, colour = TEAL, linewidth = 1.3) + geom_line(aes(p, rr * (1 - p) / (1 - rr * p)), colour = CORAL, linewidth = 1.3) +
      geom_point(aes(p0, rr * (1 - p0) / (1 - rr * p0)), colour = CORAL, size = 5) + annotate("text", x = 0.05, y = rr + 0.05, label = "risk ratio", colour = TEAL, hjust = 0, size = 5) +
      annotate("text", x = p0, y = rr * (1 - p0) / (1 - rr * p0) - 0.08, label = "odds ratio", colour = CORAL, size = 5) +
      scale_x_continuous(labels = function(x) paste0(round(100 * x), "%")) + labs(x = "How common the event is in the comparison group (p₀)", y = "Ratio") + theme_s4 }
  register("ormis", reactive({
    if (input$src == "manual") { m <- om_man(); if (is.null(m)) return(waitmsg("Type in a risk ratio and the comparison-group risk above, then press Calculate."))
      rr <- m$om_rr; p0 <- m$om_p0; or <- rr * (1 - p0) / (1 - rr * p0)
      return(list(st("Your numbers", NULL, eqb(sprintf("RR = %s, comparison risk p₀ = %s", fmt(rr), fmt(p0)))),
        st("Picture the two ratios", "For your risk ratio, the odds ratio is drawn against how common the event is. Your comparison risk is the dot.", plot = orcurve(rr, p0)),
        st("Convert the risk ratio to an odds ratio", "The odds ratio is fixed by the risk ratio and how common the event is.",
          eqb(sprintf("OR = RR (1 − p₀) ÷ (1 − RR · p₀) = %s × %s ÷ (1 − %s × %s) = <span class='big'>%s</span>", fmt(rr), fmt(1 - p0), fmt(rr), fmt(p0), fmt(or)))),
        meaning(if (p0 < 0.1) "The event is rare here (below 10%), so the OR and RR are close: the OR can be read as an RR." else sprintf("The event is common here (%s%%), so the OR (%s) sits further from 1 than the RR (%s).", round(100 * p0), fmt(or), fmt(rr)),
                sprintf("Read as a risk ratio, an OR of %s would suggest a %s%% fall in risk; the risk actually fell by %s%%.", fmt(or), round(100 * (1 - or)), round(100 * (1 - rr)))))) }
    d <- D(); if (!hasP()) return(waitmsg()); P <- d$P
    tab <- do.call(rbind, lapply(seq(0.5, 8, 0.5), function(t) { ev <- P$st == 1 & P$years <= t; kn <- ev | P$years >= t
      a <- sum(ev & kn & P$g == 1); n1 <- sum(kn & P$g == 1); c <- sum(ev & kn & P$g == 0); n0 <- sum(kn & P$g == 0)
      if (a == 0 || c == 0 || a == n1 || c == n0 || n1 + n0 < 30) return(NULL); p1 <- a / n1; p0 <- c / n0
      data.frame(t = t, a = a, b = n1 - a, c = c, d = n0 - c, p0 = p0, p1 = p1, RR = p1 / p0, OR = (p1 / (1 - p1)) / (p0 / (1 - p0))) }))
    if (is.null(tab)) return(list(st("Not possible", "No time window gives events and non-events in both groups.")))
    last <- tab[nrow(tab), ]; first <- tab[1, ]
    list(raw_step(P, d),
      st("Prepare: ask the yes/no question at many time windows", "The same question as for the risk ratio (“did the patient have the event within t years?”) is asked at 0.5, 1, 1.5 … years. The longer the window, the more patients in the comparison group have had the event."),
      picture_step(P, d),
      st("Count a 2 × 2 table at every window", NULL, body = htab(data.frame(`Within (years)` = tab$t, a = tab$a, b = tab$b, c = tab$c, d = tab$d, `Comparison risk p&#8320;` = fmt(tab$p0, 3), check.names = FALSE))),
      st("Work out both ratios at every window", "RR = p₁ ÷ p₀ and OR = (a × d) ÷ (b × c).", body = htab(data.frame(`Within (years)` = tab$t, `Comparison risk p&#8320;` = fmt(tab$p0, 3), RR = fmt(tab$RR), OR = fmt(tab$OR), Gap = fmt(tab$OR - tab$RR), check.names = FALSE)),
        plot = function() { L <- rbind(data.frame(p0 = tab$p0, v = tab$RR, m = "Risk ratio"), data.frame(p0 = tab$p0, v = tab$OR, m = "Odds ratio"))
          ggplot(L, aes(p0, v, colour = m)) + geom_hline(yintercept = 1, linetype = 2, colour = GREY) + geom_line(linewidth = 1.3) + geom_point(size = 3.5) +
            scale_colour_manual(values = c("Risk ratio" = TEAL, "Odds ratio" = CORAL), name = NULL) + scale_x_continuous(labels = function(x) paste0(round(100 * x), "%")) + labs(x = "Comparison-group risk", y = "Ratio") + theme_s4 }),
      st("Check with the formula", sprintf("At %s years the odds ratio follows from the risk ratio and the comparison risk.", last$t),
        eqb(sprintf("OR = RR (1 − p₀) ÷ (1 − RR · p₀) = %s × (1 − %s) ÷ (1 − %s × %s) = <b>%s</b>", fmt(last$RR, 3), fmt(last$p0, 3), fmt(last$RR, 3), fmt(last$p0, 3), fmt(last$RR * (1 - last$p0) / (1 - last$RR * last$p0))))),
      meaning(sprintf("At %s years the comparison risk is %s%%: RR %s and OR %s are close.", first$t, round(100 * first$p0), fmt(first$RR), fmt(first$OR)),
              sprintf("At %s years it is %s%%: RR %s but OR %s. Read as a risk ratio, the OR would overstate the effect.", last$t, round(100 * last$p0), fmt(last$RR), fmt(last$OR)),
              "Rule of thumb: below a comparison risk of about 10%, an OR can be read as an RR; above it, convert it first.")) }),
    reactive(NULL))

  # ---------- 7 difference in means
  mn_man <- manual_val("mean", c("mn_el", "mn_m1", "mn_s1", "mn_n1", "mn_cl", "mn_m0", "mn_s0", "mn_n0"), function(v) if (v$mn_n1 < 2 || v$mn_n0 < 2 || v$mn_s1 < 0 || v$mn_s0 < 0) "Each group needs at least 2 patients and a standard deviation of 0 or more.")
  meanv <- reactive({
    if (input$src == "manual") { m <- mn_man(); if (is.null(m)) return(NULL)
      return(list(E = m$mn_el, C = m$mn_cl, m1 = m$mn_m1, s1 = m$mn_s1, n1 = m$mn_n1, m0 = m$mn_m0, s0 = m$mn_s0, n0 = m$mn_n0, y = NULL, lab = "the outcome")) }
    d <- D(); if (!hasP() || !isTRUE(d$hasy)) return(NULL); P <- d$P[!is.na(d$P$y), ]; y1 <- P$y[P$g == 1]; y0 <- P$y[P$g == 0]
    if (length(y1) < 2 || length(y0) < 2) return(NULL)
    list(E = d$E, C = d$C, m1 = mean(y1), s1 = sd(y1), n1 = length(y1), m0 = mean(y0), s0 = sd(y0), n0 = length(y0), y = P, lab = d$ylab) })
  register("mean", reactive({ v <- meanv()
    if (is.null(v)) return(waitmsg(if (input$src == "manual") "Type in the means, standard deviations and numbers of patients above, then press Calculate." else "Choose a measured outcome column on “Your data” and press Calculate. The colon trial has no measured outcome after treatment, so use your own CSV or type in numbers."))
    dd <- v$m1 - v$m0; se <- sqrt(v$s1^2 / v$n1 + v$s0^2 / v$n0); l <- dd - 1.96 * se; u <- dd + 1.96 * se
    sp <- sqrt(((v$n1 - 1) * v$s1^2 + (v$n0 - 1) * v$s0^2) / (v$n1 + v$n0 - 2))
    s <- list()
    if (!is.null(v$y)) { h <- head(v$y, 20)
      s[[1]] <- st("The raw data", sprintf("Each row is one patient with the measured value of %s.", esc(v$lab)), body = htab(data.frame(Patient = esc(h$id), Group = ifelse(h$g == 1, esc(v$E), esc(v$C)), Value = fmt(h$y), check.names = FALSE)))
      s[[2]] <- st("Prepare: keep patients with a measured value", sprintf("Patients without a value are left out. %d remain: %d in %s and %d in %s.", nrow(v$y), v$n1, esc(v$E), v$n0, esc(v$C)))
      s[[3]] <- st("See the values in each group", "Every dot is one patient; the black bar is the group mean.", plot = function() ggplot(v$y, aes(ifelse(g == 1, v$E, v$C), y, colour = ifelse(g == 1, v$E, v$C))) +
        geom_jitter(width = 0.15, alpha = 0.55) + stat_summary(fun = mean, geom = "crossbar", width = 0.5, colour = INK) + scale_colour_manual(values = setNames(c(CORAL, TEAL), c(v$C, v$E)), guide = "none") + labs(x = NULL, y = v$lab) + theme_s4) }
    c(s, list(st("Summarise each group: mean and spread", "The mean is the average; the standard deviation (SD) is how far values typically sit from it.",
        eqb(sprintf("%s: mean x̄₁ = %s, SD s₁ = %s, n₁ = %d", esc(v$E), fmt(v$m1), fmt(v$s1), v$n1), sprintf("%s: mean x̄₀ = %s, SD s₀ = %s, n₀ = %d", esc(v$C), fmt(v$m0), fmt(v$s0), v$n0))),
      st("Subtract one mean from the other", "The difference is in the outcome's own units.", eqb(sprintf("difference = x̄₁ − x̄₀ = %s − %s = <span class='big'>%s</span>", fmt(v$m1), fmt(v$m0), fmt(dd)))),
      se_step("The standard error of the difference combines the spread and the size of both groups.", sprintf("SE = √(s₁²/n₁ + s₀²/n₀) = √(%s²/%d + %s²/%d) = <b>%s</b>", fmt(v$s1), v$n1, fmt(v$s0), v$n0, fmt(se, 3))),
      ci_step("The difference ± 1.96 standard errors.", eqb(sprintf("lower = %s − 1.96 × %s = <b>%s</b>", fmt(dd), fmt(se, 3), fmt(l)), sprintf("upper = %s + 1.96 × %s = <b>%s</b>", fmt(dd), fmt(se, 3), fmt(u))), scaleplot(dd, l, u, "Difference in means, line = 95% CI", ref = 0, log = FALSE)),
      st("A difference without units", "The standardised mean difference divides by the pooled SD, so studies on different scales can be compared.",
        eqb(sprintf("pooled SD = √(((n₁ − 1)s₁² + (n₀ − 1)s₀²) ÷ (n₁ + n₀ − 2)) = %s", fmt(sp, 3)), sprintf("SMD = %s ÷ %s = <b>%s</b>", fmt(dd), fmt(sp, 3), fmt(dd / sp)))),
      meaning(sprintf("<b>Difference %s</b> (95%% CI %s to %s): on average %s scored %s %s than %s.", fmt(dd), fmt(l), fmt(u), esc(v$E), fmt(abs(dd)), if (dd > 0) "higher" else "lower", esc(v$C)),
              if (l > 0 || u < 0) "The whole interval is on one side of 0, so the data point to a real difference." else "The interval includes 0, so these data cannot rule out no difference.",
              sprintf("SMD %s: about 0.2 is small, 0.5 moderate, 0.8 large.", fmt(dd / sp))))) }),
    reactive({ v <- meanv(); if (is.null(v)) return(NULL); dd <- v$m1 - v$m0; se <- sqrt(v$s1^2 / v$n1 + v$s0^2 / v$n0)
      ans(sprintf("Difference in means <b>%s</b> (95%% CI %s to %s)", fmt(dd), fmt(dd - 1.96 * se), fmt(dd + 1.96 * se))) }))

  # ---------- 8 incidence rate and rate ratio
  ra_man <- manual_val("rate", c("ra_el", "ra_e1", "ra_t1", "ra_cl", "ra_e0", "ra_t0"), function(v) if (v$ra_e1 <= 0 || v$ra_e0 <= 0 || v$ra_t1 <= 0 || v$ra_t0 <= 0) "Events and person-years must be above 0.")
  ratev <- reactive({
    if (input$src == "manual") { m <- ra_man(); if (is.null(m)) return(NULL); return(list(E = m$ra_el, C = m$ra_cl, e1 = m$ra_e1, t1 = m$ra_t1, e0 = m$ra_e0, t0 = m$ra_t0, P = NULL)) }
    d <- D(); if (!hasP()) return(NULL); P <- d$P
    list(E = d$E, C = d$C, e1 = sum(P$st[P$g == 1]), t1 = sum(P$years[P$g == 1]), e0 = sum(P$st[P$g == 0]), t0 = sum(P$years[P$g == 0]), P = P, d = d) })
  register("rate", reactive({ v <- ratev(); if (is.null(v)) return(waitmsg(if (input$src == "manual") "Type in events and person-years above, then press Calculate." else "Choose your data on “Your data” and press Calculate."))
    r1 <- v$e1 / v$t1; r0 <- v$e0 / v$t0; rr <- r1 / r0; se <- sqrt(1 / v$e1 + 1 / v$e0); l <- exp(log(rr) - 1.96 * se); u <- exp(log(rr) + 1.96 * se)
    s <- list(); if (!is.null(v$P)) s <- list(raw_step(v$P, v$d),
      st("Prepare: every patient counts for as long as they were followed", "No fixed time window is needed. Each patient adds their own years of follow-up, whether or not the event happened."),
      picture_step(v$P, v$d, txt = "Each line is one patient's follow-up. Adding all these lines up gives the person-years of each group."))
    c(s, list(st("Add up events and person-years", NULL, eqb(sprintf("%s: %d events in %s person-years", esc(v$E), v$e1, fmt(v$t1, 1)), sprintf("%s: %d events in %s person-years", esc(v$C), v$e0, fmt(v$t0, 1)))),
      st("The incidence rate in each group", "Events divided by person-years, shown per 100 person-years.",
        eqb(sprintf("%s: %d ÷ %s = <b>%s per 100 person-years</b>", esc(v$E), v$e1, fmt(v$t1, 1), fmt(100 * r1, 1)), sprintf("%s: %d ÷ %s = <b>%s per 100 person-years</b>", esc(v$C), v$e0, fmt(v$t0, 1), fmt(100 * r0, 1)))),
      st("Divide one rate by the other", NULL, eqb(sprintf("rate ratio = %s ÷ %s = <span class='big'>%s</span>", fmt(100 * r1, 2), fmt(100 * r0, 2), fmt(rr)))),
      se_step("On the log scale, the standard error depends only on the numbers of events.", sprintf("ln rate ratio = %s", fmt(log(rr), 3)), sprintf("SE = √(1/e₁ + 1/e₀) = √(1/%d + 1/%d) = <b>%s</b>", v$e1, v$e0, fmt(se, 3))),
      ci_step("1.96 standard errors either side on the log scale, then back with exp().", eqb(sprintf("lower = exp(%s − 1.96 × %s) = <b>%s</b>", fmt(log(rr), 3), fmt(se, 3), fmt(l)), sprintf("upper = exp(%s + 1.96 × %s) = <b>%s</b>", fmt(log(rr), 3), fmt(se, 3), fmt(u))), scaleplot(rr, l, u)),
      meaning(ratio_read(rr, l, u, "Rate ratio", esc(v$E), esc(v$C), "a lower event rate per year of follow-up"),
              sprintf("In plain numbers: %s against %s events per 100 person-years.", fmt(100 * r1, 1), fmt(100 * r0, 1))))) }),
    reactive({ v <- ratev(); if (is.null(v)) return(NULL); rr <- (v$e1 / v$t1) / (v$e0 / v$t0); se <- sqrt(1 / v$e1 + 1 / v$e0)
      ans(sprintf("Rate ratio <b>%s</b> (95%% CI %s to %s)", fmt(rr), fmt(exp(log(rr) - 1.96 * se)), fmt(exp(log(rr) + 1.96 * se)))) }))

  # ---------- shared survival fits
  fits <- reactive({ d <- D(); req(hasP()); P <- d$P; P$grp <- factor(ifelse(P$g == 1, d$E, d$C), levels = c(d$C, d$E))
    km <- survfit(Surv(years, st) ~ grp, data = P); cx <- coxph(Surv(years, st) ~ grp, data = P); s <- summary(cx); sd <- survdiff(Surv(years, st) ~ grp, data = P)
    list(P = P, km = km, cx = cx, hr = s$conf.int[1, 1], l = s$conf.int[1, 3], u = s$conf.int[1, 4], p = s$coefficients[1, 5], se = s$coefficients[1, 3], sd = sd, d = d) })
  kmplot <- function(f, t = NULL) function() { s <- summary(f$km, censored = TRUE)
    df <- rbind(data.frame(time = 0, surv = 1, arm = levels(f$P$grp)), data.frame(time = s$time, surv = s$surv, arm = sub("grp=", "", s$strata)))
    df <- df[order(df$arm, df$time), ]
    g <- ggplot(df, aes(time, surv, colour = arm)) + geom_step(linewidth = 1.2) + scale_colour_manual(values = setNames(c(CORAL, TEAL), levels(f$P$grp)), name = NULL) +
      scale_y_continuous(labels = function(x) paste0(round(100 * x), "%"), limits = c(0, 1)) + labs(x = "Years", y = "Proportion without the event") + theme_s4
    if (!is.null(t)) g <- g + geom_vline(xintercept = t, linetype = 2, colour = PURPLE); g }
  datawait <- function() waitmsg(if (input$src == "manual") "This measure needs every patient's time and status. Choose the colon trial or upload a CSV on “Your data”." else "Choose your data on “Your data” and press Calculate.")
  survtime_step <- function(f) { h <- head(f$P, 15)
    st("Prepare: write each patient as a survival time", "A time and whether the event was seen. A + marks a censored patient: still without the event at that time, nothing known after it.",
      body = htab(data.frame(Patient = esc(h$id), Group = as.character(h$grp), `Survival time (years)` = paste0(fmt(h$years), ifelse(h$st == 1, "", "+")), check.names = FALSE))) }

  # ---------- 9 Kaplan-Meier
  register("km", reactive({ if (!hasP() || input$src == "manual") return(datawait()); f <- fits(); d <- f$d
    lt <- summary(f$km); g0 <- lt$strata == paste0("grp=", d$C); n0 <- lt$n.risk[g0]; e0 <- lt$n.event[g0]; s0 <- lt$surv[g0]; t0 <- lt$time[g0]; k <- min(10, length(t0))
    tb <- summary(f$km)$table; stt <- summary(f$km, times = d$t, extend = TRUE); se <- stt$std.err
    list(raw_step(f$P, d), survtime_step(f), picture_step(f$P, d),
      st(sprintf("Count: the survival table for %s", esc(d$C)), "Sort by time. At each event time, the chance of getting past it is 1 − events ÷ patients still at risk. Censored patients leave the risk set without counting as events.",
        body = htab(data.frame(`Time (years)` = fmt(t0[1:k]), `At risk` = n0[1:k], Events = e0[1:k], `1 &minus; events/at risk` = fmt(1 - e0[1:k] / n0[1:k], 4), `Survival S(t)` = fmt(s0[1:k], 4), check.names = FALSE))),
      st("Estimate: multiply the chances along the way", "Survival at any time is the running product of the chances of getting past each event time.",
        eqb(sprintf("first event time: S = 1 × (1 − %d ÷ %d) = %s", e0[1], n0[1], fmt(s0[1], 4)), if (k > 1) sprintf("second: S = %s × (1 − %d ÷ %d) = %s", fmt(s0[1], 4), e0[2], n0[2], fmt(s0[2], 4)) else "", "… and so on, for each group"),
        plot = kmplot(f, d$t), h = 380),
      se_step(sprintf("Greenwood's formula gives the standard error of survival at %s years from the same table.", d$t), sprintf("SE = S(t) × √(Σ d ÷ (n (n − d))) &nbsp;→&nbsp; %s: <b>%s</b>, %s: <b>%s</b>", esc(d$C), fmt(se[1], 4), esc(d$E), fmt(se[2], 4))),
      ci_step(sprintf("Survival at %s years with its 95%% interval in each group.", d$t), eqb(sprintf("%s: %s%% (%s to %s)", esc(d$C), fmt(100 * stt$surv[1], 1), fmt(100 * stt$lower[1], 1), fmt(100 * stt$upper[1], 1)), sprintf("%s: %s%% (%s to %s)", esc(d$E), fmt(100 * stt$surv[2], 1), fmt(100 * stt$lower[2], 1), fmt(100 * stt$upper[2], 1))),
        function() ggplot(data.frame(g = c(d$C, d$E), e = stt$surv, l = stt$lower, u = stt$upper), aes(y = g, x = e, colour = g)) + geom_errorbarh(aes(xmin = l, xmax = u), height = 0, linewidth = 2) + geom_point(size = 5) +
          scale_colour_manual(values = setNames(c(CORAL, TEAL), c(d$C, d$E)), guide = "none") + scale_x_continuous(labels = function(x) paste0(round(100 * x), "%")) + labs(x = sprintf("Survival at %s years, line = 95%% CI", d$t), y = NULL) + theme_s4),
      meaning(sprintf("At %s years, %s in 100 are without the event with %s against %s in 100 with %s.", d$t, round(100 * stt$surv[2]), esc(d$E), round(100 * stt$surv[1]), esc(d$C)),
              sprintf("Median time to the event: %s with %s, %s with %s (the time by which half have had it).", if (is.na(tb[2, "median"])) "not reached" else paste(fmt(tb[2, "median"]), "years"), esc(d$E), if (is.na(tb[1, "median"])) "not reached" else paste(fmt(tb[1, "median"]), "years"), esc(d$C)),
              "To compare the two curves over the whole follow-up, go on to the hazard ratio or RMST.")) }),
    reactive({ if (!hasP() || input$src == "manual") return(NULL); f <- fits(); s <- summary(f$km, times = f$d$t, extend = TRUE)$surv
      ans(sprintf("Survival at %s years: %s <b>%s%%</b>, %s <b>%s%%</b>", f$d$t, esc(f$d$C), fmt(100 * s[1], 1), esc(f$d$E), fmt(100 * s[2], 1))) }))

  # ---------- 10 hazard ratio
  hr_man <- manual_val("hr", c("hr_el", "hr_o1", "hr_e1", "hr_cl", "hr_o0", "hr_e0"), function(v) if (any(unlist(v[c("hr_o1", "hr_e1", "hr_o0", "hr_e0")]) <= 0)) "Observed and expected events must be above 0.")
  register("hr", reactive({
    if (input$src == "manual") { m <- hr_man(); if (is.null(m)) return(waitmsg("Type in observed and expected events for each group above, then press Calculate."))
      hr <- (m$hr_o1 / m$hr_e1) / (m$hr_o0 / m$hr_e0); se <- sqrt(1 / m$hr_e1 + 1 / m$hr_e0); l <- exp(log(hr) - 1.96 * se); u <- exp(log(hr) + 1.96 * se)
      return(list(st("Your numbers", NULL, body = htab(data.frame(Group = c(esc(m$hr_el), esc(m$hr_cl)), `Observed O` = c(m$hr_o1, m$hr_o0), `Expected E` = c(m$hr_e1, m$hr_e0), check.names = FALSE))),
        st("Observed against expected", "If the groups did not differ, events would split in line with how many were at risk. O ÷ E above 1 means more events than expected.",
          eqb(sprintf("%s: O ÷ E = %s ÷ %s = %s", esc(m$hr_el), m$hr_o1, m$hr_e1, fmt(m$hr_o1 / m$hr_e1, 3)), sprintf("%s: O ÷ E = %s ÷ %s = %s", esc(m$hr_cl), m$hr_o0, m$hr_e0, fmt(m$hr_o0 / m$hr_e0, 3)))),
        st("Divide one O ÷ E by the other", NULL, eqb(sprintf("HR ≈ %s ÷ %s = <span class='big'>%s</span>", fmt(m$hr_o1 / m$hr_e1, 3), fmt(m$hr_o0 / m$hr_e0, 3), fmt(hr)))),
        se_step("On the log scale, the standard error depends on the expected events.", sprintf("ln HR = %s", fmt(log(hr), 3)), sprintf("SE ≈ √(1/E₁ + 1/E₀) = √(1/%s + 1/%s) = <b>%s</b>", m$hr_e1, m$hr_e0, fmt(se, 3))),
        ci_step("1.96 standard errors either side on the log scale, then back with exp().", eqb(sprintf("95%% CI = exp(%s ± 1.96 × %s) = <b>%s to %s</b>", fmt(log(hr), 3), fmt(se, 3), fmt(l), fmt(u))), scaleplot(hr, l, u)),
        meaning(ratio_read(hr, l, u, "Hazard ratio", esc(m$hr_el), esc(m$hr_cl), "a lower event rate at any time"), "It does not mean that fewer patients in that proportion had the event, and it has no time scale."))) }
    if (!hasP()) return(datawait()); f <- fits(); d <- f$d; O <- f$sd$obs; E <- f$sd$exp; qhr <- (O[2] / E[2]) / (O[1] / E[1])
    list(raw_step(f$P, d), survtime_step(f), picture_step(f$P, d),
      st("Count: observed against expected events", "At every event time, if the groups did not differ, the events would split in line with how many were still at risk in each. Adding up gives the expected events (E) to set against the observed events (O).",
        body = htab(data.frame(Group = c(d$C, d$E), `Observed O` = O, `Expected E` = fmt(E, 1), `O &divide; E` = fmt(O / E, 3), check.names = FALSE)),
        eqb(sprintf("quick hazard ratio = (O₁/E₁) ÷ (O₀/E₀) = %s ÷ %s = <b>%s</b>", fmt(O[2] / E[2], 3), fmt(O[1] / E[1], 3), fmt(qhr)))),
      st("Estimate: the Cox model's hazard ratio", "The Cox model finds the hazard ratio that best fits who had the event at each event time, among those still at risk.",
        eqb(sprintf("HR = <span class='big'>%s</span>", fmt(f$hr))), plot = kmplot(f), h = 360),
      se_step("The Cox model gives the standard error of ln HR; a quick check uses the expected events.", sprintf("ln HR = %s, SE = <b>%s</b>", fmt(log(f$hr), 3), fmt(f$se, 3)), sprintf("check: SE ≈ √(1/E₁ + 1/E₀) = √(1/%s + 1/%s) = %s", fmt(E[2], 1), fmt(E[1], 1), fmt(sqrt(1 / E[2] + 1 / E[1]), 3))),
      ci_step("1.96 standard errors either side on the log scale, then back with exp(); z and p from the same numbers.", eqb(sprintf("95%% CI = exp(%s ± 1.96 × %s) = <b>%s to %s</b>", fmt(log(f$hr), 3), fmt(f$se, 3), fmt(f$l), fmt(f$u)), sprintf("z = %s ÷ %s = %s, p = %s", fmt(log(f$hr), 3), fmt(f$se, 3), fmt(log(f$hr) / f$se), pv(f$p))), scaleplot(f$hr, f$l, f$u)),
      meaning(ratio_read(f$hr, f$l, f$u, "Hazard ratio", esc(d$E), esc(d$C), sprintf("a %s%% lower rate of the event (%s) at any time, if the ratio stays the same over time", round(100 * (1 - f$hr)), esc(d$ev))),
              sprintf("It does not mean %s%% fewer patients had the event, and it has no time scale: pair it with survival at a named time.", round(100 * abs(1 - f$hr))))) }),
    reactive({ if (input$src == "manual") { m <- hr_man(); if (is.null(m)) return(NULL); hr <- (m$hr_o1 / m$hr_e1) / (m$hr_o0 / m$hr_e0); se <- sqrt(1 / m$hr_e1 + 1 / m$hr_e0)
        return(ans(sprintf("Hazard ratio about <b>%s</b> (95%% CI %s to %s)", fmt(hr), fmt(exp(log(hr) - 1.96 * se)), fmt(exp(log(hr) + 1.96 * se))))) }
      if (!hasP()) return(NULL); f <- fits(); ans(sprintf("Hazard ratio <b>%s</b> (95%% CI %s to %s), p = %s", fmt(f$hr), fmt(f$l), fmt(f$u), pv(f$p))) }))

  # ---------- 11 NNT from a hazard ratio
  nh_man <- manual_val("nnthr", c("nh_hr", "nh_l", "nh_u", "nh_s0", "nh_t", "nh_el", "nh_cl"), function(v) if (v$nh_hr <= 0 || v$nh_l <= 0 || v$nh_u <= v$nh_l || v$nh_s0 <= 0 || v$nh_s0 >= 1) "Use a hazard ratio above 0, lower below upper, and survival between 0 and 1.")
  nhv <- reactive({ if (input$src == "manual") { m <- nh_man(); if (is.null(m)) return(NULL); return(list(hr = m$nh_hr, l = m$nh_l, u = m$nh_u, s0 = m$nh_s0, s1 = NA, t = m$nh_t, E = m$nh_el, C = m$nh_cl, f = NULL)) }
    if (!hasP()) return(NULL); f <- fits(); s <- summary(f$km, times = f$d$t, extend = TRUE)$surv; list(hr = f$hr, l = f$l, u = f$u, s0 = s[1], s1 = s[2], t = f$d$t, E = f$d$E, C = f$d$C, f = f) })
  register("nnthr", reactive({ v <- nhv(); if (is.null(v)) return(waitmsg(if (input$src == "manual") "Type in the hazard ratio, its limits and the control survival above, then press Calculate." else "Choose your data on “Your data” and press Calculate."))
    s1 <- v$s0^v$hr; fn <- function(h) 1 / (v$s0^h - v$s0)
    pre <- if (is.null(v$f)) list(st("Your numbers", NULL, eqb(sprintf("HR = %s (95%% CI %s to %s), S₀(%s) = %s", fmt(v$hr), fmt(v$l), fmt(v$u), v$t, fmt(v$s0, 3)))))
      else list(raw_step(v$f$P, v$f$d), picture_step(v$f$P, v$f$d, v$t),
        st("Prepare: the two numbers needed", sprintf("The hazard ratio from the Cox model, and the share of %s without the event at %s years from its survival curve.", esc(v$C), v$t),
          eqb(sprintf("HR = %s (95%% CI %s to %s), S₀(%s) = %s", fmt(v$hr), fmt(v$l), fmt(v$u), v$t, fmt(v$s0, 3))), plot = kmplot(v$f, v$t), h = 360))
    c(pre, list(st("Predict survival in the treated group", "If the hazard ratio stays the same over time, treated survival is comparison survival raised to the power of the HR.",
        eqb(sprintf("S₁ = S₀<sup>HR</sup> = %s<sup>%s</sup> = <b>%s</b>", fmt(v$s0, 3), fmt(v$hr), fmt(s1, 3)), if (!is.na(v$s1)) sprintf("observed S₁ in the data = %s", fmt(v$s1, 3)) else "")),
      st("Turn the gain into a number of patients", "One over the gain in survival.", eqb(sprintf("NNT = 1 ÷ (%s − %s) = 1 ÷ %s = <span class='big'>%s</span>", fmt(s1, 3), fmt(v$s0, 3), fmt(s1 - v$s0, 3), fmt(fn(v$hr), 1)))),
      ci_step("Put each limit of the HR in the same formula.", eqb(sprintf("1 ÷ (%s<sup>%s</sup> − %s) = %s", fmt(v$s0, 3), fmt(v$l), fmt(v$s0, 3), fmt(fn(v$l), 1)), sprintf("1 ÷ (%s<sup>%s</sup> − %s) = %s", fmt(v$s0, 3), fmt(v$u), fmt(v$s0, 3), fmt(fn(v$u), 1))), NULL),
      meaning(sprintf("<b>NNT at %s years %s</b> (95%% CI %s to %s): treat about %d patients with %s instead of %s for one more to be without the event at %s years.", v$t, fmt(fn(v$hr), 1), fmt(fn(v$l), 1), fmt(fn(v$u), 1), ceiling(abs(fn(v$hr))), esc(v$E), esc(v$C), v$t),
              if (v$u >= 1) "The upper HR limit is 1 or more, so the interval passes through infinity into harm." else "The whole interval is on the benefit side.",
              if (!is.na(v$s1)) sprintf("From the observed survival instead: 1 ÷ (%s − %s) = %s. A gap between the two suggests the hazard ratio was not constant over time.", fmt(v$s1, 3), fmt(v$s0, 3), fmt(1 / (v$s1 - v$s0), 1)) else ""))) }),
    reactive({ v <- nhv(); if (is.null(v)) return(NULL); fn <- function(h) 1 / (v$s0^h - v$s0)
      ans(sprintf("NNT at %s years <b>%s</b> (95%% CI %s to %s)", v$t, fmt(fn(v$hr), 1), fmt(fn(v$l), 1), fmt(fn(v$u), 1))) }))

  # ---------- 12 RMST
  register("rmst", reactive({ if (!hasP() || input$src == "manual") return(datawait()); f <- fits(); d <- f$d; tau <- input$tau
    tb <- summary(f$km, rmean = tau)$table; e <- tb[, "rmean"]; se <- tb[, "se(rmean)"]; dd <- e[2] - e[1]; sed <- sqrt(sum(se^2)); l <- dd - 1.96 * sed; u <- dd + 1.96 * sed
    list(raw_step(f$P, d), survtime_step(f), picture_step(f$P, d, tau, sprintf("Each line is one patient's follow-up; the dashed line is the horizon τ = %s years (change it above).", tau)),
      st("Draw the survival curves up to τ", sprintf("RMST is the area under each curve from 0 to τ = %s years.", tau), plot = function() kmplot(f, tau)() + coord_cartesian(xlim = c(0, tau)), h = 360),
      st("Estimate: add up the area under each curve", "The curve is a staircase, so its area is a sum of rectangles: survival × time to the next step.",
        body = htab(data.frame(Group = sub("grp=", "", names(e)), `RMST (years)` = fmt(e, 3), `RMST (months)` = fmt(12 * e, 1), check.names = FALSE)),
        eqb(sprintf("difference = %s − %s = %s years = <span class='big'>%s months</span>", fmt(e[2], 3), fmt(e[1], 3), fmt(dd, 3), fmt(12 * dd, 1)))),
      se_step("Each area has its own standard error; the SE of the difference combines them.", sprintf("%s: SE %s &nbsp; %s: SE %s (years)", esc(d$C), fmt(se[1], 3), esc(d$E), fmt(se[2], 3)), sprintf("SE of the difference = √(%s² + %s²) = <b>%s</b>", fmt(se[2], 3), fmt(se[1], 3), fmt(sed, 3))),
      ci_step("The difference ± 1.96 standard errors, shown in months.", eqb(sprintf("lower = (%s − 1.96 × %s) × 12 = <b>%s months</b>", fmt(dd, 3), fmt(sed, 3), fmt(12 * l, 1)), sprintf("upper = (%s + 1.96 × %s) × 12 = <b>%s months</b>", fmt(dd, 3), fmt(sed, 3), fmt(12 * u, 1))),
        scaleplot(12 * dd, 12 * l, 12 * u, "Months gained within τ, line = 95% CI", ref = 0, log = FALSE)),
      meaning(sprintf("<b>%s months gained</b> (95%% CI %s to %s): within %s years, patients with %s spent on average %s more months without the event than with %s.", fmt(12 * dd, 1), fmt(12 * l, 1), fmt(12 * u, 1), tau, esc(d$E), fmt(abs(12 * dd), 1), esc(d$C)),
              if (l > 0 || u < 0) "The whole interval is on one side of 0." else "The interval includes 0: these data cannot rule out no gain.",
              "RMST needs no assumption that the hazard ratio is constant, and it depends on the horizon τ chosen.")) }),
    reactive({ if (!hasP() || input$src == "manual") return(NULL); f <- fits(); tb <- summary(f$km, rmean = input$tau)$table; e <- tb[, "rmean"]; se <- tb[, "se(rmean)"]; dd <- e[2] - e[1]; sed <- sqrt(sum(se^2))
      ans(sprintf("Time gained within %s years: <b>%s months</b> (95%% CI %s to %s)", input$tau, fmt(12 * dd, 1), fmt(12 * (dd - 1.96 * sed), 1), fmt(12 * (dd + 1.96 * sed), 1))) }))

  # ---------- 13 natural frequencies
  fa_man <- manual_val("fact", c("fa_el", "fa_p1", "fa_cl", "fa_p0", "fa_out"), function(v) if (v$fa_p1 < 0 || v$fa_p1 > 100 || v$fa_p0 < 0 || v$fa_p0 > 100) "Percentages must be between 0 and 100.")
  fav <- reactive({ if (input$src == "manual") { m <- fa_man(); if (is.null(m)) return(NULL); return(list(E = m$fa_el, C = m$fa_cl, p1 = m$fa_p1 / 100, p0 = m$fa_p0 / 100, out = m$fa_out, f = NULL)) }
    if (!hasP()) return(NULL); f <- fits(); s <- summary(f$km, times = f$d$t, extend = TRUE)$surv
    list(E = f$d$E, C = f$d$C, p1 = s[2], p0 = s[1], out = sprintf("without the event (%s) after %s years", f$d$ev, f$d$t), f = f) })
  register("fact", reactive({ v <- fav(); if (is.null(v)) return(waitmsg(if (input$src == "manual") "Type in the two percentages and the outcome above, then press Calculate." else "Choose your data on “Your data” and press Calculate."))
    k1 <- round(100 * v$p1); k0 <- round(100 * v$p0)
    pre <- if (is.null(v$f)) list(st("Your numbers", NULL, eqb(sprintf("%s: %s%% &nbsp;&nbsp; %s: %s%%", esc(v$C), fmt(100 * v$p0, 1), esc(v$E), fmt(100 * v$p1, 1)))))
      else list(raw_step(v$f$P, v$f$d), st("Prepare: read each group's survival at the chosen time", sprintf("From the survival curves at %s years.", v$f$d$t), eqb(sprintf("%s: %s &nbsp;&nbsp; %s: %s", esc(v$C), fmt(v$p0, 3), esc(v$E), fmt(v$p1, 3))), plot = kmplot(v$f, v$f$d$t), h = 340))
    c(pre, list(st("Turn proportions into counts out of 100 people", "Multiply by 100 and round to whole people. People understand “16 out of 100” better than 0.16 or a ratio.",
        eqb(sprintf("%s × 100 = %s → <b>%d</b> &nbsp;&nbsp; %s × 100 = %s → <b>%d</b>", fmt(v$p0, 3), fmt(100 * v$p0, 1), k0, fmt(v$p1, 3), fmt(100 * v$p1, 1), k1))),
      st("Draw them", sprintf("Coloured people are %s.", esc(v$out)), body = fluidRow(column(6, h4(sprintf("%s: %d of 100", v$C, k0)), iconarray(k0, CORAL)), column(6, h4(sprintf("%s: %d of 100", v$E, k1)), iconarray(k1, TEAL)))),
      st("Put absolute and relative side by side", NULL, body = htab(data.frame(Measure = c("Out of 100", "Difference per 100", "Ratio"), Value = c(sprintf("%d vs %d", k1, k0), as.character(k1 - k0), fmt(v$p1 / v$p0)), check.names = FALSE))),
      meaning(sprintf("“Out of 100 people like you, about %d would be %s with %s, and about %d with %s.”", k0, esc(v$out), esc(v$C), k1, esc(v$E)),
              "Give both groups out of the same number, for the same time, and put harms beside benefits."))) }),
    reactive({ v <- fav(); if (is.null(v)) return(NULL); ans(sprintf("%s: <b>%d</b> of 100 &nbsp;·&nbsp; %s: <b>%d</b> of 100", esc(v$C), round(100 * v$p0), esc(v$E), round(100 * v$p1))) }))

  # ---------- 14 CI for a proportion
  pr_man <- manual_val("prop", c("pr_x", "pr_n", "pr_out"), function(v) if (v$pr_n < 1 || v$pr_x < 0 || v$pr_x > v$pr_n) "Patients with the outcome must be between 0 and all patients.")
  prv <- reactive({ if (input$src == "manual") { m <- pr_man(); if (is.null(m)) return(NULL); return(list(x = m$pr_x, n = m$pr_n, out = m$pr_out, d = NULL)) }
    d <- D(); if (!binok(d)) return(NULL); list(x = d$a, n = d$a + d$b, out = sprintf("%s who did %s%s", d$E, d$ev, by(d)), d = d) })
  register("prop", reactive({ v <- prv(); if (is.null(v)) return(waitmsg(if (input$src == "manual") "Type in the counts above, then press Calculate." else "Choose your data on “Your data” and press Calculate."))
    p <- v$x / v$n; z <- 1.96; se <- sqrt(p * (1 - p) / v$n); wl <- p - z * se; wu <- p + z * se
    cen <- (p + z^2 / (2 * v$n)) / (1 + z^2 / v$n); hw <- z * sqrt(p * (1 - p) / v$n + z^2 / (4 * v$n^2)) / (1 + z^2 / v$n)
    pre <- if (is.null(v$d)) list(st("Your numbers", NULL, eqb(sprintf("%d of %d patients: %s", v$x, v$n, esc(v$out)))),
                                  st("See them", "Orange = had the outcome; blue = did not.", body = people(v$x, v$n - v$x, v$n > 60)))
      else { b <- bin_pre(v$d); b[[length(b)]]$title <- "Count the patients in the group"; b }
    c(pre, list(st("Estimate: the proportion", sprintf("The share of patients: %s.", esc(v$out)), eqb(sprintf("p = %d ÷ %d = <span class='big'>%s</span>", v$x, v$n, fmt(p, 3)))),
      se_step("The standard error of a proportion depends on p and on how many patients there are.", sprintf("SE = √(p(1 − p)/n) = √(%s × %s ÷ %d) = <b>%s</b>", fmt(p, 3), fmt(1 - p, 3), v$n, fmt(se, 4))),
      ci_step("The simple (Wald) interval is p ± 1.96 SE. The Wilson interval is better with small groups or extreme proportions: it never runs below 0 or above 1.",
        eqb(sprintf("Wald: %s ± 1.96 × %s = <b>%s to %s</b>", fmt(p, 3), fmt(se, 4), fmt(wl, 3), fmt(wu, 3)), sprintf("Wilson: centre (p + z²/2n) ÷ (1 + z²/n) = %s, half-width %s → <b>%s to %s</b>", fmt(cen, 4), fmt(hw, 4), fmt(cen - hw, 3), fmt(cen + hw, 3))),
        function() ggplot(data.frame(m = c("Wald", "Wilson"), e = c(p, cen), l = c(wl, cen - hw), u = c(wu, cen + hw)), aes(y = m, x = e, colour = m)) + geom_errorbarh(aes(xmin = l, xmax = u), height = 0, linewidth = 2) +
          geom_point(aes(x = p), size = 5) + scale_colour_manual(values = c(Wald = CORAL, Wilson = TEAL), guide = "none") + scale_x_continuous(labels = function(x) paste0(round(100 * x), "%")) + labs(x = "Proportion, line = 95% CI", y = NULL) + theme_s4),
      meaning(sprintf("<b>%s%%</b> (Wilson 95%% CI %s%% to %s%%) of patients: %s.", fmt(100 * p, 1), fmt(100 * (cen - hw), 1), fmt(100 * (cen + hw), 1), esc(v$out)),
              if (v$n < 40 || p < 0.1 || p > 0.9) "With few patients or an extreme proportion, report the Wilson interval." else "With this many patients the two intervals are close.",
              sprintf("With 4 times as many patients, the interval would be about half as wide (± %s%% instead of ± %s%%).", fmt(100 * z * se / 2, 1), fmt(100 * z * se, 1))))) }),
    reactive({ v <- prv(); if (is.null(v)) return(NULL); p <- v$x / v$n; z <- 1.96; cen <- (p + z^2 / (2 * v$n)) / (1 + z^2 / v$n); hw <- z * sqrt(p * (1 - p) / v$n + z^2 / (4 * v$n^2)) / (1 + z^2 / v$n)
      ans(sprintf("Proportion <b>%s</b> (Wilson 95%% CI %s to %s)", fmt(p, 3), fmt(cen - hw, 3), fmt(cen + hw, 3))) }))

  # ---------- 15 coverage
  cv_man <- manual_val("cover", c("cv_p1", "cv_p0"), function(v) if (any(c(v$cv_p1, v$cv_p0) <= 0 | c(v$cv_p1, v$cv_p0) >= 1)) "True risks must be between 0 and 1.")
  cvpop <- reactive({ if (input$src == "manual") { m <- cv_man(); if (is.null(m)) return(NULL); return(list(p1 = m$cv_p1, p0 = m$cv_p0, y1 = NULL, y0 = NULL, src = "the risks you typed in", d = NULL)) }
    d <- D(); if (!hasP()) return(NULL); k <- d$P[d$P$known, ]; y1 <- as.integer(k$event[k$g == 1]); y0 <- as.integer(k$event[k$g == 0])
    list(p1 = mean(y1), p0 = mean(y0), y1 = y1, y0 = y0, src = sprintf("all %d patients with a known answer", nrow(k)), d = d) })
  sims <- reactive({ input$cv_draw; v <- cvpop(); req(v); n <- input$cv_n
    one <- function() { a <- if (is.null(v$y1)) rbinom(1, n, v$p1) / n else mean(sample(v$y1, n, TRUE)); c <- if (is.null(v$y0)) rbinom(1, n, v$p0) / n else mean(sample(v$y0, n, TRUE))
      se <- sqrt(a * (1 - a) / n + c * (1 - c) / n); c(a - c, a - c - 1.96 * se, a - c + 1.96 * se, se) }
    list(m40 = t(replicate(40, one())), m1000 = t(replicate(1000, one())), n = n) })
  register("cover", reactive({ v <- cvpop(); if (is.null(v)) return(waitmsg(if (input$src == "manual") "Type in two true risks above, then press Calculate." else "Choose your data on “Your data” and press Calculate."))
    s <- sims(); tr <- v$p1 - v$p0; one <- s$m40[1, ]; hit40 <- sum(s$m40[, 2] <= tr & s$m40[, 3] >= tr); hit <- mean(s$m1000[, 2] <= tr & s$m1000[, 3] >= tr)
    pre <- if (is.null(v$d)) list() else list(raw_step(v$d$P, v$d))
    c(pre, list(st("Prepare: the whole data as the population", sprintf("Treat %s as the whole population. Their risk difference is the true value that every smaller trial tries to estimate.", v$src), eqb(sprintf("true RD = %s − %s = <b>%s</b>", fmt(v$p1, 3), fmt(v$p0, 3), fmt(tr, 3)))),
      st("Draw one smaller trial", sprintf("Pick %d patients at random for each group (change the number above).", s$n), eqb(sprintf("risk difference in this trial = <b>%s</b>", fmt(one[1], 3)))),
      se_step("Work out this trial's standard error, as in the risk difference calculator.", sprintf("SE = √(p₁(1 − p₁)/n + p₀(1 − p₀)/n) = <b>%s</b>", fmt(one[4], 4))),
      ci_step("This trial's 95% CI: RD ± 1.96 SE. Does it catch the true value?", eqb(sprintf("%s ± 1.96 × %s = <b>%s to %s</b> → %s", fmt(one[1], 3), fmt(one[4], 4), fmt(one[2], 3), fmt(one[3], 3), if (one[2] <= tr && one[3] >= tr) "catches the true value" else "misses the true value")),
        function() ggplot() + geom_vline(xintercept = tr, colour = PURPLE, linewidth = 1.2) + geom_segment(aes(x = one[2], xend = one[3], y = 0, yend = 0), colour = TEAL, linewidth = 2) + geom_point(aes(x = one[1], y = 0), colour = TEAL, size = 5) +
          labs(x = "Risk difference; purple = true value", y = NULL) + theme_s4 + theme(axis.text.y = element_blank())),
      st("Repeat: 40 trials", sprintf("Each line is one trial's interval: blue catches the true value (purple line), orange misses. This time %d of 40 catch it.", hit40),
        plot = function() { df <- data.frame(i = 1:40, e = s$m40[, 1], l = s$m40[, 2], u = s$m40[, 3]); df$hit <- ifelse(df$l <= tr & df$u >= tr, "catches", "misses")
          ggplot(df, aes(y = i)) + geom_vline(xintercept = tr, colour = PURPLE, linewidth = 1.2) + geom_segment(aes(x = l, xend = u, yend = i, colour = hit), linewidth = 1.3) +
            geom_point(aes(x = e, colour = hit)) + scale_colour_manual(values = c(catches = TEAL, misses = CORAL), name = NULL) + labs(x = "Risk difference", y = "Trial") + theme_s4 }, h = 480),
      st("Repeat: 1,000 trials and count", NULL, eqb(sprintf("<b>%s%%</b> of 1,000 intervals catch the true value", fmt(100 * hit, 1)))),
      meaning(sprintf("About %s in 100 intervals caught the true value: that is what “95%% confidence” promises.", round(100 * hit)),
              "The 95% belongs to the method across many trials. It is not the chance that one particular interval contains the truth.",
              "Smaller trials give wider intervals, but they still catch the truth about 95 times in 100."))) }),
    reactive(NULL))

  # ---------- 16 SE, z and p
  sz_man <- manual_val("sez", c("sz_r", "sz_l", "sz_u"), function(v) if (v$sz_r <= 0 || v$sz_l <= 0 || v$sz_u <= v$sz_l) "Use positive numbers with lower below upper.")
  szv <- reactive({ if (input$src == "manual") { m <- sz_man(); if (is.null(m)) return(NULL); return(list(r = m$sz_r, l = m$sz_l, u = m$sz_u, f = NULL)) }
    if (!hasP()) return(NULL); f <- fits(); list(r = f$hr, l = f$l, u = f$u, f = f) })
  register("sez", reactive({ v <- szv(); if (is.null(v)) return(waitmsg(if (input$src == "manual") "Type in a ratio and its 95% limits above, then press Calculate." else "Choose your data on “Your data” and press Calculate."))
    se <- (log(v$u) - log(v$l)) / 3.92; z <- log(v$r) / se; p <- 2 * (1 - pnorm(abs(z)))
    pre <- if (is.null(v$f)) list(st("Your published line", "A ratio and its 95% CI, as printed in a paper.", eqb(sprintf("ratio = %s, 95%% CI %s to %s", fmt(v$r, 3), fmt(v$l, 3), fmt(v$u, 3)))))
      else list(raw_step(v$f$P, v$f$d), st("Prepare: the hazard ratio and its interval", "From the Cox model on your data (see the hazard ratio calculator).", eqb(sprintf("HR = %s, 95%% CI %s to %s", fmt(v$r, 3), fmt(v$l, 3), fmt(v$u, 3)))))
    c(pre, list(st("Picture the interval", "On a log scale the interval sits evenly around the estimate.", plot = scaleplot(v$r, v$l, v$u), h = 150),
      st("Move to the log scale", NULL, eqb(sprintf("ln %s = %s &nbsp; ln %s = %s &nbsp; ln %s = %s", fmt(v$r, 3), fmt(log(v$r), 4), fmt(v$l, 3), fmt(log(v$l), 4), fmt(v$u, 3), fmt(log(v$u), 4)))),
      se_step("A 95% interval spans 2 × 1.96 = 3.92 standard errors.", sprintf("SE = (ln U − ln L) ÷ 3.92 = (%s − (%s)) ÷ 3.92 = <b>%s</b>", fmt(log(v$u), 4), fmt(log(v$l), 4), fmt(se, 4))),
      st("The z statistic and the p-value", "z = how many standard errors the estimate is from no effect (ln 1 = 0); p = the chance of a z this far from 0 if there were truly no effect.",
        eqb(sprintf("z = %s ÷ %s = <b>%s</b>", fmt(log(v$r), 4), fmt(se, 4), fmt(z)), sprintf("two-sided p = 2[1 − Φ(%s)] = <b>%s</b> &nbsp;&nbsp; one-sided p = <b>%s</b>", fmt(abs(z)), pv(p), pv(p / 2)))),
      st("Not every value in the interval is equally likely", "The width at each value shows how well that value fits the data: widest at the estimate, about one-seventh as wide at the 95% limits.",
        plot = function() { x <- exp(seq(log(v$r) - 3.2 * se, log(v$r) + 3.2 * se, length.out = 300)); w <- exp(-((log(x) - log(v$r)) / se)^2 / 2); df <- data.frame(x = x, w = w)
          ggplot(df, aes(x)) + geom_ribbon(aes(ymin = -w, ymax = w), fill = paste0(TEAL, "33"), colour = TEAL) + geom_ribbon(data = subset(df, x >= v$l & x <= v$u), aes(ymin = -w, ymax = w), fill = TEAL, alpha = 0.25) +
            geom_vline(xintercept = v$r, colour = TEAL, linewidth = 1.2) + geom_vline(xintercept = 1, colour = CORAL, linetype = 2) + scale_x_log10(breaks = signif(c(v$l, v$r, v$u, 1), 3)) +
            labs(x = "Ratio (log scale)", y = NULL) + theme_s4 + theme(axis.text.y = element_blank()) }, h = 260),
      meaning(sprintf("<b>SE %s, z %s, two-sided p %s.</b>", fmt(se, 4), fmt(z), pv(p)), if (p < 0.05) "The 95% interval excludes 1, matching p below 0.05." else "The 95% interval includes 1, matching p of 0.05 or more.",
              "If a paper prints a p-value half this size, its test was one-sided."))) }),
    reactive({ v <- szv(); if (is.null(v)) return(NULL); se <- (log(v$u) - log(v$l)) / 3.92; z <- log(v$r) / se
      ans(sprintf("SE <b>%s</b>, z <b>%s</b>, two-sided p <b>%s</b>", fmt(se, 4), fmt(z), pv(2 * (1 - pnorm(abs(z)))))) }))

  # ---------- 17 non-inferiority
  ni_man <- manual_val("ni", c("ni_hr", "ni_l", "ni_u"), function(v) if (v$ni_hr <= 0 || v$ni_l <= 0 || v$ni_u <= v$ni_l) "Use positive numbers with lower below upper.")
  niv <- reactive({ if (input$src == "manual") { m <- ni_man(); if (is.null(m)) return(NULL); return(list(hr = m$ni_hr, l = m$ni_l, u = m$ni_u, E = "The new treatment", C = "the standard", f = NULL)) }
    if (!hasP()) return(NULL); f <- fits(); list(hr = f$hr, l = f$l, u = f$u, E = f$d$E, C = f$d$C, f = f) })
  verdict <- function(v, M) if (v$u < 1) "non-inferior and superior" else if (v$u < M) "non-inferior" else if (v$l > M) "inferior" else if (v$l > 1) "not non-inferior, and worse than the standard" else "inconclusive"
  register("ni", reactive({ v <- niv(); if (is.null(v)) return(waitmsg(if (input$src == "manual") "Type in the hazard ratio and its limits above, then press Calculate." else "Choose your data on “Your data” and press Calculate."))
    M <- input$margin
    pre <- if (is.null(v$f)) list(st("Your numbers", "A hazard ratio for the new treatment against the standard, with its 95% CI. Above 1 means more events with the new treatment.", eqb(sprintf("HR = %s, 95%% CI %s to %s", fmt(v$hr, 3), fmt(v$l, 3), fmt(v$u, 3)))))
      else list(raw_step(v$f$P, v$f$d), st("Prepare: the hazard ratio and its interval", "From the Cox model on your data (see the hazard ratio calculator). Above 1 means more events with the new treatment.", eqb(sprintf("HR = %s, 95%% CI %s to %s", fmt(v$hr, 3), fmt(v$l, 3), fmt(v$u, 3))), plot = kmplot(v$f), h = 340))
    c(pre, list(st("Fix the margin", sprintf("The largest increase in the hazard that would be accepted for another gain (lower cost, fewer side effects), set before the trial. Here: %s. Move the slider above to change it.", fmt(M))),
      st("Picture the interval against the margin", "A, B, C and D are examples; yours is in purple.",
        plot = function() { cs <- data.frame(lab = factor(c("A", "B", "C", "D", "Yours"), levels = rev(c("A", "B", "C", "D", "Yours"))), e = c(0.7, 0.95, 1.05, M + 0.2, v$hr), l = c(0.55, 0.8, 0.85, M + 0.05, v$l), u = c(0.9, M - 0.05, M + 0.15, M + 0.4, v$u), s = c(rep("example", 4), "yours"))
          ggplot(cs, aes(y = lab, x = e, colour = s)) + annotate("rect", xmin = M, xmax = Inf, ymin = -Inf, ymax = Inf, fill = CORAL, alpha = 0.1) + geom_vline(xintercept = 1, linetype = 2, colour = GREY) +
            geom_vline(xintercept = M, colour = CORAL, linewidth = 1.2) + geom_errorbarh(aes(xmin = l, xmax = u), height = 0, linewidth = 1.6) + geom_point(size = 4) +
            scale_colour_manual(values = c(example = TEAL, yours = PURPLE), guide = "none") + scale_x_log10() + labs(x = "Hazard ratio (log scale); shaded = beyond the margin", y = NULL) + theme_s4 }, h = 280),
      st("Check the upper limit against the margin", "If the worst value the data allow is still inside the margin, non-inferiority is shown.", eqb(sprintf("upper limit %s %s margin %s", fmt(v$u, 3), if (v$u < M) "&lt;" else "≥", fmt(M)))),
      st("Then check against 1", NULL, eqb(sprintf("upper limit %s %s 1 &nbsp;&nbsp; lower limit %s %s margin", fmt(v$u, 3), if (v$u < 1) "&lt;" else "≥", fmt(v$l, 3), if (v$l > M) "&gt;" else "≤"))),
      meaning(sprintf("<b>%s.</b> %s against %s: HR %s (%s to %s), margin %s.", verdict(v, M), esc(v$E), esc(v$C), fmt(v$hr, 3), fmt(v$l, 3), fmt(v$u, 3), fmt(M)),
              "A: whole interval below 1 (superior). B: below the margin but includes 1 (non-inferior). C: crosses the margin and includes 1 (inconclusive). D: whole interval beyond the margin (inferior).",
              "An interval that crosses 1 does not show equivalence; only the margin decides non-inferiority."))) }),
    reactive({ v <- niv(); if (is.null(v)) return(NULL); ans(sprintf("HR %s (%s to %s) against a margin of %s: <b>%s</b>", fmt(v$hr, 3), fmt(v$l, 3), fmt(v$u, 3), fmt(input$margin), verdict(v, input$margin))) }))
}

shinyApp(ui, server)
