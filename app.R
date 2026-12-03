# ==============================================================================
#  ACCESS HORIZON: Global Tourism Accessibility Information · Observatory
#  Dataset: 80 Destinasi · 8 Negara (Asia & Eropa) · 1.200 Pengujian Website
#  Arsitektur UI Baru: Top Panoramic Landmark Header Bar (Inspired by Reference)
#                      + Symmetrical Full-Width Editorial Cards + Scenic Skyline Footer
# ==============================================================================

# Auto-detect user R library
user_libs <- c(
  "C:/Users/Jumra/AppData/Local/R/win-library/4.6",
  file.path(Sys.getenv("LOCALAPPDATA"), "R", "win-library", paste0(R.version$major, ".", sub("\\..*", "", R.version$minor))),
  Sys.getenv("R_LIBS_USER")
)
for (l in user_libs) {
  if (nzchar(l) && dir.exists(l)) {
    .libPaths(unique(c(l, .libPaths())))
  }
}

if (!file.exists("DATASET DESTINASI WISATA DISABILITAS NEGARA KAWASAN ASIA-EROPA - Data Utama.csv")) {
  proj_sub <- "c:/Users/Jumra/OneDrive/Dokumen/dasboard Individu Dataset/Dashboard_Kelompok_8_Sidebar"
  if (dir.exists(proj_sub)) setwd(proj_sub)
}

library(shiny)
library(bslib)
library(plotly)
library(DT)
library(dplyr)
library(tidyr)
library(shinyWidgets)
library(shinycssloaders)
library(htmltools)

# ==============================================================================
# 1. CUSTOM VECTOR SVG ICON LIBRARY & PANORAMIC LANDMARK SKYLINE ARTWORK
# ==============================================================================

svg_icon <- function(name, size = 18, stroke = "currentColor", class = "") {
  paths <- list(
    access_horizon_logo = '
      <path d="M3 16.5c4.5-3.2 13.5-3.2 18 0" stroke="#FBBF24" stroke-width="2" stroke-linecap="round"/>
      <path d="M5.5 19.5c3.8-2 9.2-2 13 0" stroke="#93C5FD" stroke-width="1.6" stroke-linecap="round"/>
      <path d="M12 2.4v2M5.2 5l1.4 1.4M18.8 5l-1.4 1.4" stroke="#FDE047" stroke-width="1.9" stroke-linecap="round"/>
      <circle cx="12.5" cy="7.2" r="1.8" fill="#FFFFFF" stroke="none"/>
      <path d="M11.5 10.2h3.5M11.5 10.2l-.6 4.2h4.6l1.4 3.2" stroke="#FFFFFF" stroke-width="2.1" stroke-linecap="round" stroke-linejoin="round"/>
      <path d="M9.5 11.8a3.8 3.8 0 1 0 5.1 4.8" stroke="#A7F3D0" stroke-width="2.1" stroke-linecap="round"/>',
    speaker      = '<polygon points="11 5 6 9 2 9 2 15 6 15 11 19 11 5" stroke-width="2" stroke-linejoin="round"/><path d="M15.5 8.5a5 5 0 0 1 0 7M18.5 5.5a9 9 0 0 1 0 13" stroke-width="2" stroke-linecap="round"/>',
    stop_circle  = '<circle cx="12" cy="12" r="9" stroke-width="2"/><rect x="9" y="9" width="6" height="6" rx="1" fill="currentColor"/>',
    eye          = '<path d="M2 12s3.6-7 10-7 10 7 10 7-3.6 7-10 7-10-7-10-7z" stroke-width="2"/><circle cx="12" cy="12" r="3" stroke-width="2"/>',
    palette      = '<circle cx="12" cy="12" r="9" stroke-width="2"/><circle cx="9" cy="10" r="1.2" fill="currentColor"/><circle cx="14.5" cy="9" r="1.2" fill="currentColor"/><circle cx="16" cy="13.5" r="1.2" fill="currentColor"/><circle cx="10.5" cy="15.5" r="1.2" fill="currentColor"/>',
    globe        = '<circle cx="12" cy="12" r="9" stroke-width="2"/><path d="M3 12h18M12 3a14 14 0 0 1 0 18M12 3a14 14 0 0 0 0 18" stroke-width="1.8"/>',
    moon         = '<path d="M21 12.79A9 9 0 1 1 11.21 3 7 7 0 0 0 21 12.79z" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"/>',
    sun          = '<circle cx="12" cy="12" r="4" stroke-width="2"/><path d="M12 2v2M12 20v2M4.93 4.93l1.41 1.41M17.66 17.66l1.41 1.41M2 12h2M20 12h2M4.93 19.07l1.41-1.41M17.66 6.34l1.41-1.41" stroke-width="2" stroke-linecap="round"/>',
    pin          = '<path d="M12 21s-6-5.3-6-10.5A6 6 0 1 1 18 10.5C18 15.7 12 21 12 21z" stroke-width="2"/><circle cx="12" cy="10.5" r="2.2" stroke-width="2"/>',
    scale        = '<path d="M12 3v18M5 7h14M5 7l-2.5 6h5L5 7zM19 7l-2.5 6h5L19 7zM8 21h8" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"/>',
    check        = '<path d="M20 6L9 17l-5-5" stroke-width="2.4" stroke-linecap="round" stroke-linejoin="round"/>',
    search       = '<circle cx="11" cy="11" r="7" stroke-width="2"/><path d="M21 21l-4.35-4.35" stroke-width="2" stroke-linecap="round"/>',
    crown        = '<path d="M3 17l2-9 5 4 2-6 2 6 5-4 2 9H3z" stroke-width="2" stroke-linejoin="round"/><line x1="4" y1="20" x2="20" y2="20" stroke-width="2" stroke-linecap="round"/>',
    compass      = '<circle cx="12" cy="12" r="9" stroke-width="2"/><polygon points="15.5,8.5 13.5,13.5 8.5,15.5 10.5,10.5" fill="currentColor" stroke="none"/>',
    target       = '<circle cx="12" cy="12" r="9" stroke-width="2"/><circle cx="12" cy="12" r="5" stroke-width="2"/><circle cx="12" cy="12" r="1.5" fill="currentColor"/>',
    trend_up     = '<path d="M3 17l6-6 4 4 8-8M16 7h5v5" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"/>',
    book         = '<path d="M4 19.5A2.5 2.5 0 0 1 6.5 17H20M4 19.5V5a2 2 0 0 1 2-2h14v18H6.5A2.5 2.5 0 0 1 4 19.5z" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"/>',
    building     = '<rect x="4" y="3" width="16" height="18" rx="1.5" stroke-width="2"/><path d="M9 7h1M14 7h1M9 11h1M14 11h1M9 15h1M14 15h1M10 21v-3h4v3" stroke-width="2" stroke-linecap="round"/>',
    shield       = '<path d="M12 22s8-4 8-10V5l-8-3-8 3v7c0 6 8 10 8 10z" stroke-width="2" stroke-linejoin="round"/><path d="M9 12l2 2 4-4" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"/>',
    sliders      = '<path d="M4 21v-7M4 10V3M12 21v-9M12 8V3M20 21v-5M20 12V3M1 14h6M9 8h6M17 16h6" stroke-width="2" stroke-linecap="round"/>',
    wheelchair   = '<circle cx="12" cy="5.5" r="1.8" fill="currentColor" stroke="none"/><path d="M11 9h4M11 9l-.6 4.5h4.8l1.6 4" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"/><path d="M8.8 11.2a4 4 0 1 0 5.4 5.1" stroke-width="2" stroke-linecap="round"/>',
    ear          = '<path d="M6 8.5a6.5 6.5 0 1 1 13 0c0 6-6 6-6 10a3.5 3.5 0 1 1-7 0" stroke-width="2" stroke-linecap="round"/><path d="M15 8.5a2.5 2.5 0 0 0-5 0v1a2 2 0 1 1 0 4" stroke-width="2" stroke-linecap="round"/>',
    sparkles     = '<path d="M12 3l1.8 4.8L18.5 9.5l-4.7 1.8L12 16l-1.8-4.7L5.5 9.5l4.7-1.7L12 3z" stroke-width="2" stroke-linejoin="round"/>'
  )
  body <- paths[[name]]
  if (is.null(body)) body <- paths[["globe"]]
  HTML(sprintf(
    '<svg xmlns="http://www.w3.org/2000/svg" width="%d" height="%d" viewBox="0 0 24 24" fill="none" stroke="%s" class="ui-svg-icon %s" aria-hidden="true" style="flex-shrink:0; display:inline-block; vertical-align:middle;">%s</svg>',
    size, size, stroke, class, body
  ))
}

# Panoramic World Landmarks Skyline SVG (Editorial Pastel Architectural Style + Interactive Animations)
panoramic_skyline_svg <- function(mode = "header") {
  if (mode == "header") {
    return('
      <svg viewBox="0 0 1200 185" width="100%" height="100%" preserveAspectRatio="xMidYMax slice" xmlns="http://www.w3.org/2000/svg">
        <!-- Sun & Clouds positioned in open upper-middle sky so title/logo stay 100% clear -->
        <circle class="anim-sun" cx="650" cy="36" r="22" fill="#FDE68A" opacity="0.14"/>
        <g class="anim-cloud" opacity="0.12">
          <ellipse cx="485" cy="32" rx="44" ry="9" fill="#FFFFFF"/>
          <ellipse cx="910" cy="40" rx="48" ry="10" fill="#FFFFFF"/>
        </g>
        <!-- Soaring White Birds -->
        <g class="anim-bird" fill="#FFFFFF" opacity="0.58">
          <path d="M565 40 Q571 33 577 40 Q571 37 565 40 Z"/>
          <path d="M584 29 Q589 23 594 29 Q589 27 584 29 Z"/>
        </g>
        <g class="anim-bird-2" fill="#FFFFFF" opacity="0.52">
          <path d="M815 48 Q821 41 827 48 Q821 45 815 48 Z"/>
        </g>
        <!-- Subtle Low-Contrast Architectural Silhouettes along bottom edge -->
        <g opacity="0.09" transform="translate(0, 22)">
          <path d="M68 185 L88 106 L96 36 L101 36 L109 106 L129 185 L113 185 Q98.5 148 84 185 Z" fill="#FFFFFF"/>
          <rect x="188" y="68" width="30" height="117" fill="#FFFFFF"/>
          <polygon points="188,68 203,38 218,68" fill="#E2E8F0"/>
          <path d="M286 185 L286 112 L380 105 L408 122 L408 185 Z" fill="#FFFFFF"/>
          <path d="M475 185 L483 88 L490 56 L497 88 L505 185 Z" fill="#FFFFFF"/>
          <path d="M508 185 L516 70 L523 38 L530 70 L538 185 Z" fill="#FFFFFF"/>
          <path d="M541 185 L549 88 L556 56 L563 88 L571 185 Z" fill="#FFFFFF"/>
          <polygon points="630,185 705,94 780,185" fill="#E2E8F0"/>
          <rect x="742" y="124" width="58" height="6" rx="2" fill="#FFFFFF"/>
          <rect x="752" y="130" width="6" height="55" fill="#FFFFFF"/>
          <rect x="784" y="130" width="6" height="55" fill="#FFFFFF"/>
          <rect x="868" y="76" width="9" height="109" fill="#FFFFFF"/>
          <rect x="857" y="72" width="31" height="13" rx="4" fill="#93C5FD"/>
          <line x1="872.5" y1="36" x2="872.5" y2="72" stroke="#FFFFFF" stroke-width="3"/>
          <rect x="954" y="96" width="14" height="89" fill="#FFFFFF"/>
          <rect x="978" y="96" width="14" height="89" fill="#FFFFFF"/>
          <rect x="1002" y="96" width="14" height="89" fill="#FFFFFF"/>
          <path d="M942 94 Q985 84 1030 93 L1026 101 Q985 93 944 101 Z" fill="#6EE7B7"/>
          <polygon points="1096,52 1104,52 1108,162 1092,162" fill="#FFFFFF"/>
          <polygon points="1076,162 1124,162 1134,185 1066,185" fill="#E2E8F0"/>
        </g>
        <rect y="180" width="1200" height="5" fill="#FFFFFF" opacity="0.12"/>
      </svg>
    ')
  } else if (mode == "footer") {
    # Editorial Pastel Risograph Interactive Monuments Skyline Footer (Image #5 Style!)
    return('
      <svg viewBox="0 0 1200 155" width="100%" height="132" preserveAspectRatio="xMidYMax slice" xmlns="http://www.w3.org/2000/svg">
        <!-- Soft Pastel Clouds & Birds -->
        <g class="anim-cloud" opacity="0.72">
          <ellipse cx="195" cy="26" rx="34" ry="8" fill="#E0F2FE"/>
          <ellipse cx="645" cy="22" rx="40" ry="9" fill="#E0F2FE"/>
          <ellipse cx="995" cy="28" rx="32" ry="8" fill="#FCE7F3"/>
        </g>
        <g class="anim-bird" fill="#60A5FA" opacity="0.75">
          <path d="M350 28 Q356 22 362 28 Q356 25 350 28 Z"/>
          <path d="M368 20 Q373 15 378 20 Q373 18 368 20 Z"/>
        </g>
        <g class="anim-bird-2" fill="#6378DB" opacity="0.68">
          <path d="M845 24 Q851 18 857 24 Q851 21 845 24 Z"/>
        </g>

        <!-- 1. PRANCIS: Notre-Dame / Eiffel Editorial Pastel -->
        <g class="footer-monument" data-country="Prancis" onclick="jumpCountry(this.dataset.country)">
          <title>Prancis · Klik untuk eksplorasi profil aksesibilitas</title>
          <rect x="28" y="64" width="66" height="82" fill="#FFF2DC" stroke="#E8D1B5" stroke-width="1"/>
          <rect x="34" y="34" width="20" height="44" fill="#FFF2DC" stroke="#E8D1B5" stroke-width="1"/>
          <rect x="68" y="34" width="20" height="44" fill="#FFF2DC" stroke="#E8D1B5" stroke-width="1"/>
          <rect x="39" y="42" width="4" height="22" rx="2" fill="#1D4ED8"/>
          <rect x="45" y="42" width="4" height="22" rx="2" fill="#1D4ED8"/>
          <rect x="73" y="42" width="4" height="22" rx="2" fill="#1D4ED8"/>
          <rect x="79" y="42" width="4" height="22" rx="2" fill="#1D4ED8"/>
          <circle cx="61" cy="96" r="10" fill="#93C5FD" stroke="#3B82F6" stroke-width="1.2"/>
          <path d="M34 146 L34 126 Q42 115 50 126 L50 146 Z" fill="#60A5FA"/>
          <path d="M53 146 L53 122 Q61 110 69 122 L69 146 Z" fill="#3B82F6"/>
          <path d="M72 146 L72 126 Q80 115 88 126 L88 146 Z" fill="#60A5FA"/>
          <circle class="anim-sway" cx="98" cy="126" r="15" fill="#10B981"/>
          <circle class="anim-sway" cx="106" cy="134" r="11" fill="#34D399"/>
        </g>

        <!-- 2. INGGRIS: Big Ben Pastel Stone & Blue Roof -->
        <g class="footer-monument" data-country="Inggris" onclick="jumpCountry(this.dataset.country)">
          <title>Inggris · Klik untuk eksplorasi profil aksesibilitas</title>
          <rect x="162" y="44" width="32" height="102" fill="#FDE8C8" stroke="#E2C49A" stroke-width="1"/>
          <polygon points="160,44 178,12 196,44" fill="#3B82F6"/>
          <rect x="166" y="76" width="24" height="24" rx="4" fill="#FFFDF8"/>
          <circle cx="178" cy="88" r="8" fill="#FEF08A" stroke="#1D4ED8" stroke-width="1.5"/>
          <rect x="168" y="108" width="6" height="22" rx="3" fill="#60A5FA"/>
          <rect x="182" y="108" width="6" height="22" rx="3" fill="#60A5FA"/>
          <rect x="194" y="102" width="34" height="44" fill="#FFF3E0"/>
          <rect x="200" y="112" width="8" height="14" rx="4" fill="#60A5FA"/>
          <rect x="214" y="112" width="8" height="14" rx="4" fill="#60A5FA"/>
          <circle class="anim-sway" cx="152" cy="132" r="13" fill="#34D399"/>
        </g>

        <!-- 3. ITALIA: Colosseum Warm Limestone & Cobalt Arches -->
        <g class="footer-monument" data-country="Italia" onclick="jumpCountry(this.dataset.country)">
          <title>Italia · Klik untuk eksplorasi profil aksesibilitas</title>
          <path d="M278 146 L278 72 L368 66 L388 84 L388 146 Z" fill="#FFF1DC" stroke="#E8D1B5" stroke-width="1"/>
          <g fill="#60A5FA">
            <rect x="290" y="84" width="11" height="18" rx="5.5"/><rect x="310" y="82" width="11" height="18" rx="5.5"/>
            <rect x="330" y="80" width="11" height="18" rx="5.5"/><rect x="350" y="82" width="11" height="18" rx="5.5"/>
            <rect x="290" y="114" width="11" height="22" rx="5.5"/><rect x="310" y="114" width="11" height="22" rx="5.5"/>
            <rect x="330" y="114" width="11" height="22" rx="5.5"/><rect x="350" y="114" width="11" height="22" rx="5.5"/>
          </g>
          <path d="M262 146 Q269 94 276 146 Z" fill="#059669"/>
          <path d="M392 146 Q399 98 406 146 Z" fill="#10B981"/>
        </g>

        <!-- 4. SPANYOL: Sagrada Familia Cream & Cobalt Spires -->
        <g class="footer-monument" data-country="Spanyol" onclick="jumpCountry(this.dataset.country)">
          <title>Spanyol · Klik untuk eksplorasi profil aksesibilitas</title>
          <path d="M446 146 L454 58 L460 28 L466 58 L474 146 Z" fill="#FDE8C8"/>
          <path d="M476 146 L484 44 L491 14 L498 44 L506 146 Z" fill="#FFF3E0"/>
          <path d="M508 146 L516 58 L522 28 L528 58 L536 146 Z" fill="#FDE8C8"/>
          <rect x="448" y="96" width="86" height="50" fill="#FFF3E0" stroke="#E8D1B5" stroke-width="1"/>
          <circle cx="491" cy="112" r="9" fill="#93C5FD" stroke="#2563EB" stroke-width="1.2"/>
          <circle cx="460" cy="28" r="3" fill="#F59E0B"/><circle cx="491" cy="14" r="3.5" fill="#F59E0B"/><circle cx="522" cy="28" r="3" fill="#F59E0B"/>
          <circle class="anim-sway" cx="542" cy="130" r="14" fill="#34D399"/>
        </g>

        <!-- 5. JEPANG: Mt. Fuji & Pastel Torii Shrine -->
        <g class="footer-monument" data-country="Jepang" onclick="jumpCountry(this.dataset.country)">
          <title>Jepang · Klik untuk eksplorasi profil aksesibilitas</title>
          <polygon points="586,146 644,58 702,146" fill="#BFDBFE"/>
          <polygon points="622,90 644,58 666,90 654,84 644,92 634,84" fill="#FFFFFF"/>
          <rect x="668" y="94" width="54" height="6" rx="2" fill="#F87171"/>
          <rect x="674" y="106" width="42" height="4" fill="#EF4444"/>
          <rect x="680" y="100" width="6" height="46" fill="#F87171"/>
          <rect x="704" y="100" width="6" height="46" fill="#F87171"/>
          <circle class="anim-sway" cx="592" cy="134" r="13" fill="#FBCFE8"/>
        </g>

        <!-- 6. KOREA SELATAN: N Seoul Tower & Hanok Roof -->
        <g class="footer-monument" data-country="Korea Selatan" onclick="jumpCountry(this.dataset.country)">
          <title>Korea Selatan · Klik untuk eksplorasi profil aksesibilitas</title>
          <path d="M766 146 Q808 102 850 146 Z" fill="#A7F3D0"/>
          <rect x="803" y="48" width="10" height="98" fill="#FFF3E0" stroke="#CBD5E1" stroke-width="1"/>
          <rect x="791" y="44" width="34" height="12" rx="4" fill="#3B82F6"/>
          <line x1="808" y1="16" x2="808" y2="44" stroke="#60A5FA" stroke-width="2.5"/>
          <circle cx="808" cy="16" r="3.5" fill="#F59E0B"/>
          <path d="M756 146 L764 126 L802 126 L810 146 Z" fill="#FDE8C8"/>
          <path d="M758 126 Q783 116 808 126 Z" fill="#2563EB"/>
        </g>

        <!-- 7. SINGAPURA: Marina Bay Sands & Pastel Greenery -->
        <g class="footer-monument" data-country="Singapura" onclick="jumpCountry(this.dataset.country)">
          <title>Singapura · Klik untuk eksplorasi profil aksesibilitas</title>
          <rect x="892" y="68" width="15" height="78" rx="2" fill="#FFF3E0" stroke="#93C5FD" stroke-width="1"/>
          <rect x="914" y="68" width="15" height="78" rx="2" fill="#FFF3E0" stroke="#93C5FD" stroke-width="1"/>
          <rect x="936" y="68" width="15" height="78" rx="2" fill="#FFF3E0" stroke="#93C5FD" stroke-width="1"/>
          <rect x="896" y="76" width="7" height="62" fill="#60A5FA" opacity="0.75"/>
          <rect x="918" y="76" width="7" height="62" fill="#60A5FA" opacity="0.75"/>
          <rect x="940" y="76" width="7" height="62" fill="#60A5FA" opacity="0.75"/>
          <path d="M880 66 Q921 55 966 65 L962 72 Q921 64 882 72 Z" fill="#10B981"/>
          <circle class="anim-sway" cx="968" cy="132" r="14" fill="#34D399"/>
        </g>

        <!-- 8. INDONESIA: Candi & Monas Cream + Emerald -->
        <g class="footer-monument" data-country="Indonesia" onclick="jumpCountry(this.dataset.country)">
          <title>Indonesia · Klik untuk eksplorasi profil aksesibilitas</title>
          <rect x="1012" y="122" width="76" height="24" fill="#FDE8C8"/>
          <rect x="1024" y="106" width="52" height="16" fill="#FFF3E0"/>
          <path d="M1042 106 Q1050 82 1058 106 Z" fill="#60A5FA"/>
          <polygon points="1126,34 1134,34 1138,128 1122,128" fill="#FFFDF8" stroke="#CBD5E1" stroke-width="1"/>
          <polygon points="1108,128 1152,128 1162,146 1098,146" fill="#FDE8C8"/>
          <circle cx="1130" cy="27" r="5" fill="#F59E0B"/>
          <circle class="anim-sway" cx="1166" cy="132" r="15" fill="#10B981"/>
        </g>

        <!-- Calm Editorial Canal & Quay Baseboard -->
        <rect y="144" width="1200" height="6" fill="#60A5FA" opacity="0.78"/>
        <rect y="150" width="1200" height="5" fill="#FDE8C8"/>
      </svg>
    ')
  } else {
    # Compact Interactive Sidebar Bottom Skyline (8 Countries Miniature Editorial)
    return('
      <svg viewBox="0 0 360 72" width="100%" height="36" preserveAspectRatio="xMidYMax meet" xmlns="http://www.w3.org/2000/svg">
        <g class="anim-cloud" opacity="0.32"><ellipse cx="75" cy="14" rx="22" ry="5" fill="#FFFFFF"/><ellipse cx="265" cy="12" rx="24" ry="5" fill="#FFFFFF"/></g>
        <g class="anim-bird" fill="#FDE68A" opacity="0.85"><path d="M148 16 Q152 12 156 16 Q152 14 148 16 Z"/></g>
        <!-- 1. Prancis -->
        <g class="footer-monument" data-country="Prancis" onclick="jumpCountry(this.dataset.country)">
          <title>Prancis</title>
          <rect x="8" y="34" width="28" height="32" fill="#FFF2DC"/>
          <rect x="11" y="20" width="8" height="16" fill="#FFF2DC"/><rect x="25" y="20" width="8" height="16" fill="#FFF2DC"/>
          <rect x="13" y="23" width="3" height="9" fill="#3B82F6"/><rect x="27" y="23" width="3" height="9" fill="#3B82F6"/>
          <circle cx="22" cy="48" r="5" fill="#60A5FA"/>
        </g>
        <!-- 2. Inggris -->
        <g class="footer-monument" data-country="Inggris" onclick="jumpCountry(this.dataset.country)">
          <title>Inggris</title>
          <rect x="46" y="22" width="16" height="44" fill="#FDE8C8"/>
          <polygon points="45,22 54,8 63,22" fill="#60A5FA"/>
          <circle cx="54" cy="34" r="4" fill="#FEF08A"/>
        </g>
        <!-- 3. Italia -->
        <g class="footer-monument" data-country="Italia" onclick="jumpCountry(this.dataset.country)">
          <title>Italia</title>
          <path d="M74 66 L74 36 L112 33 L120 40 L120 66 Z" fill="#FFF1DC"/>
          <rect x="81" y="42" width="6" height="10" rx="3" fill="#60A5FA"/>
          <rect x="93" y="42" width="6" height="10" rx="3" fill="#60A5FA"/>
          <rect x="105" y="42" width="6" height="10" rx="3" fill="#60A5FA"/>
        </g>
        <!-- 4. Spanyol -->
        <g class="footer-monument" data-country="Spanyol" onclick="jumpCountry(this.dataset.country)">
          <title>Spanyol</title>
          <path d="M132 66 L136 26 L140 16 L144 26 L148 66 Z" fill="#FDE8C8"/>
          <path d="M148 66 L152 20 L156 10 L160 20 L164 66 Z" fill="#FFF3E0"/>
          <path d="M164 66 L168 26 L172 16 L176 26 L180 66 Z" fill="#FDE8C8"/>
          <circle cx="156" cy="10" r="2" fill="#F59E0B"/>
        </g>
        <!-- 5. Jepang -->
        <g class="footer-monument" data-country="Jepang" onclick="jumpCountry(this.dataset.country)">
          <title>Jepang</title>
          <polygon points="188,66 208,30 228,66" fill="#BFDBFE"/>
          <polygon points="200,44 208,30 216,44" fill="#FFFFFF"/>
          <rect x="214" y="45" width="22" height="3.5" fill="#F87171"/>
          <rect x="218" y="48.5" width="3" height="17.5" fill="#F87171"/><rect x="229" y="48.5" width="3" height="17.5" fill="#F87171"/>
        </g>
        <!-- 6. Korea Selatan -->
        <g class="footer-monument" data-country="Korea Selatan" onclick="jumpCountry(this.dataset.country)">
          <title>Korea Selatan</title>
          <rect x="252" y="24" width="5" height="42" fill="#FFF3E0"/>
          <rect x="246" y="22" width="17" height="6" rx="2" fill="#60A5FA"/>
          <line x1="254.5" y1="10" x2="254.5" y2="22" stroke="#FFFFFF" stroke-width="1.5"/>
          <circle cx="254.5" cy="10" r="2" fill="#F59E0B"/>
        </g>
        <!-- 7. Singapura -->
        <g class="footer-monument" data-country="Singapura" onclick="jumpCountry(this.dataset.country)">
          <title>Singapura</title>
          <rect x="276" y="34" width="6" height="32" fill="#FFF3E0"/><rect x="285" y="34" width="6" height="32" fill="#FFF3E0"/><rect x="294" y="34" width="6" height="32" fill="#FFF3E0"/>
          <path d="M271 33 Q288 28 306 33 L304 36 Q288 32 272 36 Z" fill="#34D399"/>
        </g>
        <!-- 8. Indonesia -->
        <g class="footer-monument" data-country="Indonesia" onclick="jumpCountry(this.dataset.country)">
          <title>Indonesia</title>
          <rect x="312" y="54" width="24" height="12" fill="#FDE8C8"/>
          <path d="M320 54 Q324 44 328 54 Z" fill="#60A5FA"/>
          <polygon points="342,20 346,20 348,58 340,58" fill="#FFFDF8"/>
          <polygon points="335,58 353,58 356,66 332,66" fill="#FDE8C8"/>
          <circle cx="344" cy="16" r="2.5" fill="#F59E0B"/>
        </g>
        <rect y="65" width="360" height="3.5" fill="#60A5FA" opacity="0.82"/>
        <rect y="68.5" width="360" height="3.5" fill="#FDE8C8"/>
      </svg>
    ')
  }
}

flag_badge_cache <- local({
  flags <- list(
    "Prancis"       = '<rect width="8" height="16" x="0" fill="#1D4ED8"/><rect width="8" height="16" x="8" fill="#FFFFFF"/><rect width="8" height="16" x="16" fill="#DC2626"/>',
    "Inggris"       = '<rect width="24" height="16" fill="#1E3A8A"/><path d="M0 0L24 16M24 0L0 16" stroke="#FFFFFF" stroke-width="2.6"/><path d="M0 0L24 16M24 0L0 16" stroke="#DC2626" stroke-width="1.2"/><path d="M12 0v16M0 8h24" stroke="#FFFFFF" stroke-width="4.2"/><path d="M12 0v16M0 8h24" stroke="#DC2626" stroke-width="2.4"/>',
    "Italia"        = '<rect width="8" height="16" x="0" fill="#059669"/><rect width="8" height="16" x="8" fill="#FFFFFF"/><rect width="8" height="16" x="16" fill="#DC2626"/>',
    "Spanyol"       = '<rect width="24" height="4" y="0" fill="#DC2626"/><rect width="24" height="8" y="4" fill="#FACC15"/><rect width="24" height="4" y="12" fill="#DC2626"/>',
    "Jepang"        = '<rect width="24" height="16" fill="#FFFFFF"/><circle cx="12" cy="8" r="4.5" fill="#E11D48"/>',
    "Korea Selatan" = '<rect width="24" height="16" fill="#FFFFFF"/><circle cx="12" cy="8" r="4.2" fill="#DC2626"/><path d="M12 8a4.2 4.2 0 0 1-4.2 0 2.1 2.1 0 0 0 4.2 0z" fill="#1D4ED8"/><path d="M7.8 8a4.2 4.2 0 0 0 8.4 0c0-1.2-2.1-1.2-4.2 0s-4.2 1.2-4.2 0z" fill="#1D4ED8"/>',
    "Singapura"     = '<rect width="24" height="8" y="0" fill="#E11D48"/><rect width="24" height="8" y="8" fill="#FFFFFF"/><circle cx="6.5" cy="4" r="2.3" fill="#FFFFFF"/><circle cx="7.5" cy="4" r="2" fill="#E11D48"/>',
    "Indonesia"     = '<rect width="24" height="8" y="0" fill="#DC2626"/><rect width="24" height="8" y="8" fill="#FFFFFF"/>'
  )
  vapply(flags, function(inn) {
    sprintf('<svg xmlns="http://www.w3.org/2000/svg" width="20" height="14" viewBox="0 0 24 16" style="border-radius:3px; box-shadow:0 1px 3px rgba(0,0,0,0.2); flex-shrink:0; vertical-align:middle;">%s</svg>', inn)
  }, character(1))
})
flag_badge_default <- '<svg xmlns="http://www.w3.org/2000/svg" width="20" height="14" viewBox="0 0 24 16" style="border-radius:3px; box-shadow:0 1px 3px rgba(0,0,0,0.2); flex-shrink:0; vertical-align:middle;"><rect width="24" height="16" fill="#64748B"/></svg>'

svg_flag_badge <- function(neg) {
  out <- flag_badge_cache[[neg]]
  if (is.null(out)) flag_badge_default else out
}

# ==============================================================================
# 2. LOAD & PREPARE UPDATED DATASET (80 DESTINASI · 8 NEGARA)
# ==============================================================================

data_utama <- read.csv(
  "DATASET DESTINASI WISATA DISABILITAS NEGARA KAWASAN ASIA-EROPA - Data Utama.csv",
  stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM", check.names = FALSE
)

data_bukti <- read.csv(
  "DATASET DESTINASI WISATA DISABILITAS NEGARA KAWASAN ASIA-EROPA - Bukti dan Sumber.csv",
  stringsAsFactors = FALSE, fileEncoding = "UTF-8-BOM", check.names = FALSE
)

names(data_utama) <- c(
  "Negara", "Kawasan", "Kota", "Destinasi", "Jenis", "URL",
  "F1", "F2", "F3", "F4", "F5",
  "S1", "S2", "S3", "L1", "L2", "T1",
  "I1", "I2", "I3", "I4",
  "Total_1", "Total_0", "Persen_Raw"
)

names(data_bukti) <- c(
  "Negara", "Kota", "Destinasi", "Kode", "Indikator",
  "Hasil", "Keterangan", "Judul_Sumber", "URL_Sumber"
)

data_utama <- data_utama %>% mutate(across(c(Negara, Kawasan, Kota, Destinasi, Jenis, URL), trimws))
data_bukti <- data_bukti %>% mutate(across(c(Negara, Kota, Destinasi, Kode, Indikator, Hasil, Keterangan, Judul_Sumber, URL_Sumber), trimws))

ind_fisik        <- c("F1", "F2", "F3", "F4", "F5")
ind_sensorik     <- c("S1", "S2", "S3")
ind_layanan      <- c("L1", "L2")
ind_transportasi <- c("T1")
ind_informasi    <- c("I1", "I2", "I3", "I4")
all_indicators   <- c(ind_fisik, ind_sensorik, ind_layanan, ind_transportasi, ind_informasi)

data_utama <- data_utama %>%
  mutate(across(all_of(all_indicators), ~ suppressWarnings(as.numeric(.x)))) %>%
  mutate(
    Total_1 = suppressWarnings(as.numeric(Total_1)),
    Total_0 = suppressWarnings(as.numeric(Total_0)),
    Persen  = suppressWarnings(as.numeric(gsub(",", ".", Persen_Raw))),
    Is_BT   = is.na(Persen)
  ) %>%
  mutate(
    Skor_Fisik          = ifelse(Is_BT, NA_real_, rowSums(select(., all_of(ind_fisik)), na.rm = TRUE)),
    Skor_Sensorik       = ifelse(Is_BT, NA_real_, rowSums(select(., all_of(ind_sensorik)), na.rm = TRUE)),
    Skor_Layanan        = ifelse(Is_BT, NA_real_, rowSums(select(., all_of(ind_layanan)), na.rm = TRUE)),
    Skor_Transportasi   = ifelse(Is_BT, NA_real_, ifelse(is.na(T1), 0, T1)),
    Skor_Informasi      = ifelse(Is_BT, NA_real_, rowSums(select(., all_of(ind_informasi)), na.rm = TRUE)),
    Persen_Fisik        = round(Skor_Fisik / 5 * 100, 1),
    Persen_Sensorik     = round(Skor_Sensorik / 3 * 100, 1),
    Persen_Layanan      = round(Skor_Layanan / 2 * 100, 1),
    Persen_Transportasi = round(Skor_Transportasi / 1 * 100, 1),
    Persen_Informasi    = round(Skor_Informasi / 4 * 100, 1),
    Skor_KursiRoda      = ifelse(Is_BT, 0, round((Skor_Fisik + ifelse(is.na(L2), 0, L2)) / 6 * 100, 1)),
    Skor_Tunanetra      = ifelse(Is_BT, 0, round((ifelse(is.na(S2), 0, S2) + ifelse(is.na(S3), 0, S3)) / 2 * 100, 1)),
    Skor_Tunarungu      = ifelse(Is_BT, 0, round((ifelse(is.na(S1), 0, S1) + ifelse(is.na(I4), 0, I4)) / 2 * 100, 1)),
    Kategori_Wisata = case_when(
      grepl("museum|galeri|sains|budaya", tolower(Jenis)) ~ "Museum & Budaya",
      grepl("istana|benteng|monumen|sejarah|arkeologi|kuil|keagamaan", tolower(Jenis)) ~ "Situs Sejarah & Monumen",
      grepl("hiburan|kebun binatang|margasatwa|akuarium|rekreasi", tolower(Jenis)) ~ "Taman Hiburan & Konservasi",
      grepl("menara|observasi|ikon|pencakar", tolower(Jenis)) ~ "Menara & Observasi",
      TRUE ~ "Taman Kota & Kawasan Wisata"
    )
  )

data_valid <- data_utama %>% filter(!Is_BT)

country_coords <- data.frame(
  Negara   = c("Prancis", "Inggris", "Italia", "Spanyol", "Jepang", "Korea Selatan", "Singapura", "Indonesia"),
  ISO3     = c("FRA", "GBR", "ITA", "ESP", "JPN", "KOR", "SGP", "IDN"),
  Lat      = c(46.2276, 55.3781, 41.8719, 40.4637, 36.2048, 35.9078, 1.3521, -2.5489),
  Lon      = c(2.2137, -3.4360, 12.5674, -3.7492, 138.2529, 127.7669, 103.8198, 118.0149),
  LabelPos = c("middle right", "top left", "bottom right", "bottom left", "bottom center", "top left", "top left", "bottom center"),
  stringsAsFactors = FALSE
)

country_theme_colors <- c(
  "Prancis"       = "#0D9488",
  "Inggris"       = "#0284C7",
  "Italia"        = "#EA580C",
  "Spanyol"       = "#DB2777",
  "Jepang"        = "#E11D48",
  "Korea Selatan" = "#6366F1",
  "Singapura"     = "#059669",
  "Indonesia"     = "#DC2626"
)

country_theme_gradients <- c(
  "Prancis"       = "linear-gradient(135deg, #115E59 0%, #0D9488 100%)",
  "Inggris"       = "linear-gradient(135deg, #075985 0%, #0284C7 100%)",
  "Italia"        = "linear-gradient(135deg, #9A3412 0%, #EA580C 100%)",
  "Spanyol"       = "linear-gradient(135deg, #831843 0%, #DB2777 100%)",
  "Jepang"        = "linear-gradient(135deg, #881337 0%, #F43F5E 100%)",
  "Korea Selatan" = "linear-gradient(135deg, #312E81 0%, #6366F1 100%)",
  "Singapura"     = "linear-gradient(135deg, #065F46 0%, #10B981 100%)",
  "Indonesia"     = "linear-gradient(135deg, #7F1D1D 0%, #D97706 100%)"
)

data_negara <- data_valid %>%
  group_by(Negara, Kawasan) %>%
  summarise(
    Jml_Valid     = n(),
    Total_Skor    = sum(Total_1, na.rm = TRUE),
    Persen_Total  = round(mean(Persen, na.rm = TRUE), 1),
    Median_Pct    = round(median(Persen, na.rm = TRUE), 1),
    Min_Pct       = round(min(Persen, na.rm = TRUE), 1),
    Max_Pct       = round(max(Persen, na.rm = TRUE), 1),
    SD_Pct        = round(sd(Persen, na.rm = TRUE), 1),
    Fisik         = round(sum(Skor_Fisik, na.rm = TRUE) / (n() * 5) * 100, 1),
    Sensorik      = round(sum(Skor_Sensorik, na.rm = TRUE) / (n() * 3) * 100, 1),
    Layanan       = round(sum(Skor_Layanan, na.rm = TRUE) / (n() * 2) * 100, 1),
    Transportasi  = round(sum(Skor_Transportasi, na.rm = TRUE) / (n() * 1) * 100, 1),
    Informasi     = round(sum(Skor_Informasi, na.rm = TRUE) / (n() * 4) * 100, 1),
    .groups = "drop"
  ) %>%
  left_join(data_utama %>% group_by(Negara) %>% summarise(Jml_Destinasi = n(), Jml_BT = sum(Is_BT), .groups = "drop"), by = "Negara") %>%
  left_join(country_coords, by = "Negara") %>%
  arrange(desc(Persen_Total))

data_kawasan <- data_valid %>%
  group_by(Kawasan) %>%
  summarise(
    Jml_Valid    = n(),
    Persen_Rata  = round(mean(Persen, na.rm = TRUE), 1),
    Fisik        = round(sum(Skor_Fisik, na.rm = TRUE) / (n() * 5) * 100, 1),
    Sensorik     = round(sum(Skor_Sensorik, na.rm = TRUE) / (n() * 3) * 100, 1),
    Layanan      = round(sum(Skor_Layanan, na.rm = TRUE) / (n() * 2) * 100, 1),
    Transportasi = round(sum(Skor_Transportasi, na.rm = TRUE) / (n() * 1) * 100, 1),
    Informasi    = round(sum(Skor_Informasi, na.rm = TRUE) / (n() * 4) * 100, 1),
    .groups = "drop"
  )

negara_list <- c("Prancis", "Inggris", "Italia", "Spanyol", "Jepang", "Korea Selatan", "Singapura", "Indonesia")

ind_labels_id <- c(
  F1 = "Jalur Ramp", F2 = "Toilet Aksesibel", F3 = "Lift Aksesibel", F4 = "Parkir Khusus", F5 = "Jalur Masuk Aksesibel",
  S1 = "Bahasa Isyarat", S2 = "Audio Deskripsi", S3 = "Taktil & Braille",
  L1 = "Layanan Pendamping", L2 = "Pinjam Kursi Roda", T1 = "Transportasi Aksesibel",
  I1 = "Halaman Aksesibilitas", I2 = "Kemudahan Akses Info", I3 = "Kelengkapan Info", I4 = "Kontak Bantuan"
)

ind_labels_en <- c(
  F1 = "Ramps & Slopes", F2 = "Accessible Restrooms", F3 = "Elevators", F4 = "Disabled Parking", F5 = "Accessible Entrance",
  S1 = "Sign Language", S2 = "Audio Description", S3 = "Tactile & Braille",
  L1 = "Staff Assistance", L2 = "Wheelchair Loan", T1 = "Accessible Transport",
  I1 = "Accessibility Page", I2 = "Ease of Finding Info", I3 = "Info Completeness", I4 = "Dedicated Support Contact"
)

get_landmark_svg <- function(neg) {
  switch(neg,
    # PRANCIS: Notre-Dame de Paris & Seine Canal (Exact Editorial Pastel Risograph Style!)
    "Prancis" = '<svg viewBox="0 0 360 190" width="100%" height="100%" preserveAspectRatio="xMidYMid slice">
      <defs><linearGradient id="gFR" x1="0" y1="0" x2="0" y2="1"><stop offset="0%" stop-color="#60A5FA"/><stop offset="62%" stop-color="#93C5FD"/><stop offset="100%" stop-color="#FFF7ED"/></linearGradient></defs>
      <rect width="360" height="190" fill="url(#gFR)"/>
      <g class="anim-cloud" opacity="0.55"><ellipse cx="75" cy="36" rx="34" ry="8" fill="#FFFFFF"/><ellipse cx="295" cy="40" rx="28" ry="7" fill="#FFFFFF"/></g>
      <g class="anim-bird" fill="#FFFFFF"><path d="M126 28 Q132 22 138 28 Q132 25 126 28 Z"/></g>
      <g class="anim-bird-2" fill="#FFFFFF"><path d="M68 62 Q73 57 78 62 Q73 60 68 62 Z"/></g>
      <!-- Parisian Mansard Wing -->
      <rect x="0" y="122" width="112" height="46" fill="#E0F2FE"/>
      <polygon points="0,122 12,110 105,110 112,122" fill="#1E3A8A"/>
      <g fill="#60A5FA"><rect x="14" y="130" width="8" height="12"/><rect x="30" y="130" width="8" height="12"/><rect x="46" y="130" width="8" height="12"/><rect x="62" y="130" width="8" height="12"/></g>
      <!-- Notre-Dame Cathedral Facade -->
      <rect x="112" y="72" width="136" height="96" fill="#FFF3E0" stroke="#FDE6C4" stroke-width="1"/>
      <rect x="122" y="34" width="42" height="46" fill="#FFF5E6" stroke="#FDE6C4" stroke-width="1"/>
      <rect x="196" y="34" width="42" height="46" fill="#FFF5E6" stroke="#FDE6C4" stroke-width="1"/>
      <rect x="128" y="36" width="30" height="6" fill="#F59E0B" opacity="0.8"/>
      <rect x="202" y="36" width="30" height="6" fill="#F59E0B" opacity="0.8"/>
      <g fill="#1D4ED8">
        <rect x="131" y="45" width="9" height="28" rx="4.5"/><rect x="145" y="45" width="9" height="28" rx="4.5"/>
        <rect x="205" y="45" width="9" height="28" rx="4.5"/><rect x="219" y="45" width="9" height="28" rx="4.5"/>
      </g>
      <!-- Rose Window & Arched Portals -->
      <circle cx="180" cy="112" r="17" fill="#93C5FD" stroke="#60A5FA" stroke-width="1.5"/>
      <circle cx="180" cy="112" r="10" fill="none" stroke="#FFFFFF" stroke-width="1.2" stroke-dasharray="2 2"/>
      <path d="M122 168 L122 142 Q137 126 152 142 L152 168 Z" fill="#60A5FA"/>
      <path d="M162 168 L162 138 Q180 120 198 138 L198 168 Z" fill="#3B82F6"/>
      <path d="M208 168 L208 142 Q223 126 238 142 L238 168 Z" fill="#60A5FA"/>
      <path d="M171 168 L171 148 Q180 138 189 148 L189 168 Z" fill="#F59E0B" opacity="0.85"/>
      <!-- Lush Emerald Trees -->
      <circle class="anim-sway" cx="298" cy="118" r="46" fill="#059669"/>
      <circle class="anim-sway" cx="268" cy="144" r="24" fill="#34D399"/>
      <!-- Calm Blue Canal & Cream Stone Quay -->
      <rect y="164" width="360" height="6" fill="#10B981"/>
      <rect y="170" width="360" height="10" fill="#60A5FA"/>
      <g class="anim-water" stroke="#E0F2FE" stroke-width="1.5" stroke-linecap="round"><line x1="80" y1="175" x2="180" y2="175"/><line x1="210" y1="175" x2="290" y2="175"/></g>
      <rect y="180" width="360" height="10" fill="#FDE8C8"/>
    </svg>',
    # INGGRIS: Big Ben, Westminster & Thames (Pastel Cream & Cobalt)
    "Inggris" = '<svg viewBox="0 0 360 190" width="100%" height="100%" preserveAspectRatio="xMidYMid slice">
      <defs><linearGradient id="gUK" x1="0" y1="0" x2="0" y2="1"><stop offset="0%" stop-color="#7DD3FC"/><stop offset="65%" stop-color="#BAE6FD"/><stop offset="100%" stop-color="#FEF9C3"/></linearGradient></defs>
      <rect width="360" height="190" fill="url(#gUK)"/>
      <g class="anim-cloud" opacity="0.65"><ellipse cx="80" cy="38" rx="36" ry="9" fill="#FFFFFF"/><ellipse cx="295" cy="46" rx="30" ry="8" fill="#FFFFFF"/></g>
      <g class="anim-bird" fill="#FFFFFF"><path d="M245 34 Q251 28 257 34 Q251 31 245 34 Z"/></g>
      <g class="anim-bird-2" fill="#FFFFFF"><path d="M98 62 Q103 57 108 62 Q103 60 98 62 Z"/></g>
      <!-- Distant London Eye Soft Pastel -->
      <circle cx="265" cy="114" r="42" fill="none" stroke="#FFFFFF" stroke-width="3" opacity="0.85"/>
      <circle cx="265" cy="114" r="34" fill="none" stroke="#60A5FA" stroke-width="1.5" stroke-dasharray="5 4"/>
      <!-- Westminster Palace & Elizabeth Tower -->
      <rect x="165" y="104" width="105" height="64" fill="#FFF3E0" stroke="#FDE6C4" stroke-width="1"/>
      <g fill="#60A5FA"><rect x="176" y="116" width="9" height="22" rx="4.5"/><rect x="193" y="116" width="9" height="22" rx="4.5"/><rect x="210" y="116" width="9" height="22" rx="4.5"/><rect x="227" y="116" width="9" height="22" rx="4.5"/><rect x="244" y="116" width="9" height="22" rx="4.5"/></g>
      <rect x="122" y="48" width="44" height="120" fill="#FDE8C8" stroke="#E8C99B" stroke-width="1"/>
      <polygon points="118,48 144,14 170,48" fill="#2563EB"/>
      <rect x="128" y="60" width="32" height="32" rx="4" fill="#FFFFFF"/>
      <circle cx="144" cy="76" r="12" fill="#FEF08A" stroke="#1D4ED8" stroke-width="1.8"/>
      <g fill="#3B82F6"><rect x="132" y="102" width="8" height="32" rx="4"/><rect x="148" y="102" width="8" height="32" rx="4"/></g>
      <circle class="anim-sway" cx="64" cy="140" r="32" fill="#10B981"/><circle class="anim-sway" cx="98" cy="150" r="20" fill="#34D399"/>
      <rect y="168" width="360" height="12" fill="#60A5FA"/>
      <g class="anim-water" stroke="#E0F2FE" stroke-width="1.5" stroke-linecap="round"><line x1="115" y1="174" x2="230" y2="174"/></g>
      <rect y="180" width="360" height="10" fill="#FDE8C8"/>
    </svg>',
    # ITALIA: Colosseum & Mediterranean Pines (Warm Cream, Pastel Peach Sky & Emerald)
    "Italia" = '<svg viewBox="0 0 360 190" width="100%" height="100%" preserveAspectRatio="xMidYMid slice">
      <defs><linearGradient id="gIT" x1="0" y1="0" x2="0" y2="1"><stop offset="0%" stop-color="#93C5FD"/><stop offset="55%" stop-color="#FED7AA"/><stop offset="100%" stop-color="#FEF3C7"/></linearGradient></defs>
      <rect width="360" height="190" fill="url(#gIT)"/>
      <circle class="anim-sun" cx="295" cy="44" r="26" fill="#FEF08A" opacity="0.65"/>
      <circle cx="295" cy="44" r="16" fill="#FFFFFF" opacity="0.92"/>
      <g class="anim-bird" fill="#FFFFFF"><path d="M105 38 Q111 32 117 38 Q111 35 105 38 Z"/></g>
      <path d="M0 154 Q115 118 230 144 T360 134 L360 172 L0 172 Z" fill="#A7F3D0" opacity="0.7"/>
      <!-- Colosseum Cream Facade -->
      <path d="M72 168 L72 68 L188 60 L282 86 L282 168 Z" fill="#FFF3E0" stroke="#F5D0A9" stroke-width="1.2"/>
      <rect x="72" y="96" width="210" height="4" fill="#FDBA74"/>
      <rect x="72" y="130" width="210" height="4" fill="#FDBA74"/>
      <g fill="#3B82F6">
        <rect x="88" y="72" width="14" height="22" rx="7"/><rect x="116" y="70" width="14" height="22" rx="7"/><rect x="144" y="68" width="14" height="22" rx="7"/><rect x="172" y="68" width="14" height="22" rx="7"/>
        <rect x="88" y="104" width="14" height="22" rx="7"/><rect x="116" y="104" width="14" height="22" rx="7"/><rect x="144" y="104" width="14" height="22" rx="7"/><rect x="172" y="104" width="14" height="22" rx="7"/><rect x="200" y="104" width="14" height="22" rx="7"/>
        <rect x="88" y="138" width="14" height="26" rx="7"/><rect x="116" y="138" width="14" height="26" rx="7"/><rect x="144" y="138" width="14" height="26" rx="7"/><rect x="172" y="138" width="14" height="26" rx="7"/><rect x="200" y="138" width="14" height="26" rx="7"/><rect x="228" y="138" width="14" height="26" rx="7"/>
      </g>
      <path class="anim-sway" d="M28 168 Q38 96 48 168 Z" fill="#059669"/><path class="anim-sway" d="M312 168 Q324 92 336 168 Z" fill="#10B981"/>
      <rect y="168" width="360" height="12" fill="#60A5FA"/>
      <rect y="180" width="360" height="10" fill="#FDE8C8"/>
    </svg>',
    # SPANYOL: Sagrada Familia Editorial Cream, Coral & Pastel Sky
    "Spanyol" = '<svg viewBox="0 0 360 190" width="100%" height="100%" preserveAspectRatio="xMidYMid slice">
      <defs><linearGradient id="gES" x1="0" y1="0" x2="0" y2="1"><stop offset="0%" stop-color="#7DD3FC"/><stop offset="58%" stop-color="#FBCFE8"/><stop offset="100%" stop-color="#FEF3C7"/></linearGradient></defs>
      <rect width="360" height="190" fill="url(#gES)"/>
      <circle class="anim-sun" cx="76" cy="48" r="26" fill="#FEF08A" opacity="0.68"/>
      <circle cx="76" cy="48" r="16" fill="#FFFFFF" opacity="0.92"/>
      <g class="anim-bird" fill="#FFFFFF"><path d="M250 36 Q256 30 262 36 Q256 33 250 36 Z"/></g>
      <path d="M122 168 L130 56 L138 22 L146 56 L154 168 Z" fill="#FFF3E0" stroke="#F5D0A9" stroke-width="1"/>
      <path d="M162 168 L171 40 L180 10 L189 40 L198 168 Z" fill="#FDE8C8" stroke="#E8C99B" stroke-width="1"/>
      <path d="M206 168 L214 56 L222 22 L230 56 L238 168 Z" fill="#FFF3E0" stroke="#F5D0A9" stroke-width="1"/>
      <rect x="118" y="106" width="124" height="62" fill="#FFF5E6" stroke="#FDE6C4" stroke-width="1"/>
      <circle cx="180" cy="126" r="12" fill="#93C5FD" stroke="#2563EB" stroke-width="1.4"/>
      <path d="M142 168 L142 148 Q154 136 166 148 L166 168 Z" fill="#60A5FA"/>
      <path d="M194 168 L194 148 Q206 136 218 148 L218 168 Z" fill="#60A5FA"/>
      <circle cx="138" cy="22" r="4" fill="#F59E0B"/><circle cx="180" cy="10" r="4.5" fill="#F59E0B"/><circle cx="222" cy="22" r="4" fill="#F59E0B"/>
      <circle class="anim-sway" cx="298" cy="134" r="32" fill="#10B981"/><circle class="anim-sway" cx="60" cy="144" r="24" fill="#34D399"/>
      <rect y="168" width="360" height="12" fill="#60A5FA"/>
      <rect y="180" width="360" height="10" fill="#FDE8C8"/>
    </svg>',
    # JEPANG: Mt. Fuji, Pastel Pagoda/Torii & Sakura Sky
    "Jepang" = '<svg viewBox="0 0 360 190" width="100%" height="100%" preserveAspectRatio="xMidYMid slice">
      <defs><linearGradient id="gJP" x1="0" y1="0" x2="0" y2="1"><stop offset="0%" stop-color="#93C5FD"/><stop offset="60%" stop-color="#FCE7F3"/><stop offset="100%" stop-color="#FFF7ED"/></linearGradient></defs>
      <rect width="360" height="190" fill="url(#gJP)"/>
      <circle class="anim-sun" cx="272" cy="48" r="28" fill="#FECDD3" opacity="0.72"/>
      <circle cx="272" cy="48" r="18" fill="#FB7185" opacity="0.88"/>
      <g class="anim-cloud" opacity="0.75"><ellipse cx="88" cy="42" rx="34" ry="8" fill="#FFFFFF"/></g>
      <g class="anim-bird" fill="#FFFFFF"><path d="M175 34 Q181 28 187 34 Q181 31 175 34 Z"/></g>
      <polygon points="10,168 128,64 246,168" fill="#60A5FA" opacity="0.75"/>
      <polygon points="99,90 128,64 157,90 142,84 128,94 114,84" fill="#FFFFFF"/>
      <!-- Five-Story Pastel Cream Pagoda & Torii -->
      <rect x="208" y="96" width="92" height="8" rx="3" fill="#EF4444"/>
      <rect x="216" y="114" width="76" height="6" fill="#F87171"/>
      <rect x="224" y="104" width="8" height="64" fill="#EF4444"/><rect x="276" y="104" width="8" height="64" fill="#EF4444"/>
      <circle class="anim-sway" cx="56" cy="142" r="24" fill="#F9A8D4"/><circle class="anim-sway" cx="318" cy="142" r="26" fill="#34D399"/>
      <rect y="168" width="360" height="12" fill="#60A5FA"/>
      <g class="anim-water" stroke="#FFFFFF" stroke-width="1.5" stroke-linecap="round" opacity="0.75"><line x1="190" y1="174" x2="295" y2="174"/></g>
      <rect y="180" width="360" height="10" fill="#FDE8C8"/>
    </svg>',
    # KOREA SELATAN: Gyeongbokgung Hanok Palace & N Seoul Tower Pastel
    "Korea Selatan" = '<svg viewBox="0 0 360 190" width="100%" height="100%" preserveAspectRatio="xMidYMid slice">
      <defs><linearGradient id="gKR" x1="0" y1="0" x2="0" y2="1"><stop offset="0%" stop-color="#60A5FA"/><stop offset="62%" stop-color="#C7D2FE"/><stop offset="100%" stop-color="#FFF7ED"/></linearGradient></defs>
      <rect width="360" height="190" fill="url(#gKR)"/>
      <g class="anim-cloud" opacity="0.72"><ellipse cx="275" cy="40" rx="36" ry="9" fill="#FFFFFF"/></g>
      <g class="anim-bird" fill="#FFFFFF"><path d="M90 36 Q96 30 102 36 Q96 33 90 36 Z"/></g>
      <path d="M0 162 Q92 98 184 134 Q276 92 360 158 L360 172 L0 172 Z" fill="#A7F3D0" opacity="0.82"/>
      <!-- N Seoul Tower Cream & Cobalt -->
      <rect x="228" y="44" width="10" height="124" fill="#FFF3E0" stroke="#CBD5E1" stroke-width="1"/>
      <rect x="214" y="40" width="38" height="14" rx="4" fill="#2563EB"/>
      <line x1="233" y1="14" x2="233" y2="40" stroke="#FFFFFF" stroke-width="3"/>
      <!-- Gyeongbokgung Gate -->
      <rect x="64" y="128" width="102" height="40" fill="#FFF3E0" stroke="#F5D0A9" stroke-width="1"/>
      <path d="M52 128 Q115 106 178 128 Z" fill="#1D4ED8"/>
      <path d="M64 114 Q115 96 166 114 Z" fill="#3B82F6"/>
      <rect x="103" y="140" width="24" height="28" rx="12" fill="#60A5FA"/>
      <circle class="anim-sway" cx="312" cy="138" r="28" fill="#10B981"/>
      <rect y="168" width="360" height="12" fill="#60A5FA"/>
      <rect y="180" width="360" height="10" fill="#FDE8C8"/>
    </svg>',
    # SINGAPURA: Marina Bay Sands & Gardens Supertrees Pastel Sky
    "Singapura" = '<svg viewBox="0 0 360 190" width="100%" height="100%" preserveAspectRatio="xMidYMid slice">
      <defs><linearGradient id="gSG" x1="0" y1="0" x2="0" y2="1"><stop offset="0%" stop-color="#60A5FA"/><stop offset="60%" stop-color="#BAE6FD"/><stop offset="100%" stop-color="#ECFDF5"/></linearGradient></defs>
      <rect width="360" height="190" fill="url(#gSG)"/>
      <circle class="anim-sun" cx="292" cy="44" r="24" fill="#FEF08A" opacity="0.65"/>
      <circle cx="292" cy="44" r="14" fill="#FFFFFF" opacity="0.92"/>
      <g class="anim-cloud" opacity="0.7"><ellipse cx="82" cy="40" rx="34" ry="8" fill="#FFFFFF"/></g>
      <g class="anim-bird" fill="#FFFFFF"><path d="M180 32 Q186 26 192 32 Q186 29 180 32 Z"/></g>
      <!-- Marina Bay Sands Pastel Facade -->
      <rect x="98" y="68" width="22" height="100" rx="2" fill="#FFF3E0" stroke="#93C5FD" stroke-width="1"/>
      <rect x="136" y="68" width="22" height="100" rx="2" fill="#FFF3E0" stroke="#93C5FD" stroke-width="1"/>
      <rect x="174" y="68" width="22" height="100" rx="2" fill="#FFF3E0" stroke="#93C5FD" stroke-width="1"/>
      <g fill="#3B82F6" opacity="0.72"><rect x="104" y="78" width="10" height="82"/><rect x="142" y="78" width="10" height="82"/><rect x="180" y="78" width="10" height="82"/></g>
      <path d="M80 66 Q148 54 224 65 L218 74 Q148 64 82 74 Z" fill="#10B981"/>
      <!-- Pastel Supertree Grove -->
      <ellipse cx="275" cy="112" rx="28" ry="8" fill="#EC4899" opacity="0.82"/>
      <rect x="272" y="114" width="6" height="54" fill="#059669"/>
      <circle class="anim-sway" cx="46" cy="140" r="28" fill="#34D399"/>
      <rect y="168" width="360" height="12" fill="#60A5FA"/>
      <g class="anim-water" stroke="#FFFFFF" stroke-width="1.5" stroke-linecap="round" opacity="0.75"><line x1="90" y1="174" x2="215" y2="174"/></g>
      <rect y="180" width="360" height="10" fill="#FDE8C8"/>
    </svg>',
    # INDONESIA: Candi Pura & Monas Editorial Pastel Waterfront (Image #5 Style!)
    '<svg viewBox="0 0 360 190" width="100%" height="100%" preserveAspectRatio="xMidYMid slice">
      <defs><linearGradient id="gID" x1="0" y1="0" x2="0" y2="1"><stop offset="0%" stop-color="#60A5FA"/><stop offset="62%" stop-color="#BAE6FD"/><stop offset="100%" stop-color="#FFF7ED"/></linearGradient></defs>
      <rect width="360" height="190" fill="url(#gID)"/>
      <circle class="anim-sun" cx="68" cy="44" r="25" fill="#FEF08A" opacity="0.65"/>
      <circle cx="68" cy="44" r="14" fill="#FFFFFF" opacity="0.92"/>
      <g class="anim-cloud" opacity="0.72"><ellipse cx="270" cy="38" rx="34" ry="8" fill="#FFFFFF"/></g>
      <g class="anim-bird" fill="#FFFFFF"><path d="M135 30 Q141 24 147 30 Q141 27 135 30 Z"/></g>
      <g class="anim-bird-2" fill="#FFFFFF"><path d="M210 52 Q215 47 220 52 Q215 50 210 52 Z"/></g>
      <!-- Soft Emerald Ridge & Heritage Candi -->
      <path d="M0 150 Q90 105 180 138 Q270 100 360 144 L360 172 L0 172 Z" fill="#A7F3D0" opacity="0.8"/>
      <rect x="64" y="114" width="112" height="54" fill="#FFF3E0" stroke="#F5D0A9" stroke-width="1"/>
      <rect x="82" y="96" width="76" height="18" fill="#FDE8C8"/>
      <polygon points="94,96 120,76 146,96" fill="#2563EB"/>
      <polygon points="102,78 120,62 138,78" fill="#3B82F6"/>
      <polygon points="109,64 120,48 131,64" fill="#60A5FA"/>
      <path d="M108 168 L108 142 Q120 128 132 142 L132 168 Z" fill="#3B82F6"/>
      <!-- Monas Obelisk Cream & Gold -->
      <polygon points="222,38 230,38 234,142 218,142" fill="#FFFDF8" stroke="#E2E8F0" stroke-width="1"/>
      <polygon points="200,142 252,142 262,168 190,168" fill="#FDE8C8"/>
      <circle cx="226" cy="30" r="6" fill="#F59E0B"/>
      <circle class="anim-sway" cx="308" cy="126" r="38" fill="#059669"/>
      <circle class="anim-sway" cx="282" cy="148" r="22" fill="#34D399"/>
      <rect y="168" width="360" height="12" fill="#60A5FA"/>
      <g class="anim-water" stroke="#FFFFFF" stroke-width="1.5" stroke-linecap="round" opacity="0.78"><line x1="115" y1="174" x2="235" y2="174"/></g>
      <rect y="180" width="360" height="10" fill="#FDE8C8"/>
    </svg>'
  )
}

# ==============================================================================
# 3. BILINGUAL DICTIONARY
# ==============================================================================

i18n <- list(
  id = list(
    app_sub        = "Global Tourism Accessibility Information · Observatory",
    nav_overview   = "BERANDA",
    nav_desc       = "DESKRIPTIF",
    nav_heatmap    = "HEATMAP",
    nav_regresi    = "REGRESI",
    nav_katalog    = "KATALOG",
    nav_metode     = "METODOLOGI",
    nav_bisnis     = "PELUANG USAHA",
    page_overview  = c("Beranda Eksekutif", "Access Horizon · Audit 80 Destinasi Eropa & Asia (1.200 Pengujian Website)"),
    page_desc      = c("Visualisasi Deskriptif", "Perbandingan capaian 8 negara, 5 dimensi & statistik deskriptif"),
    page_heatmap   = c("Matriks Heatmap", "Pemetaan ketersediaan 15 indikator pada 80 destinasi wisata"),
    page_regresi   = c("Analisis Regresi OLS", "Pengaruh faktor digital, fisik, sensorik & kawasan terhadap skor aksesibilitas"),
    page_katalog   = c("Katalog Destinasi", "Eksplorasi 80 destinasi lengkap dengan bukti verifikasi & sumber resmi"),
    page_metode    = c("Metodologi Penelitian", "Landasan UN CRPD Pasal 9, 15 indikator penilaian & penanganan status BT"),
    page_bisnis    = c("Peluang Usaha Inklusif", "Solusi bisnis berbasis akar masalah data: S1 (32,9%), T1 (35,4%), S3 (40,5%) & Optimasi Web"),
    kpi_dest       = "Total Destinasi",
    kpi_country    = "Negara (4 EU · 4 Asia)",
    kpi_tests      = "Pengujian Website",
    kpi_gap        = "Gap Eropa vs Asia",
    explore_title  = "Peta Sebaran Global & Profil Negara",
    explore_sub    = "Pilih negara di bawah atau klik titik pada peta untuk memperbarui Showcase Landmark",
    gauge_tit      = "Indeks Kepatuhan Global (N = 79 Valid)",
    gauge_sub      = "Dari 1.185 cek valid (1 destinasi berstatus BT / Forbidden)",
    tts_btn        = "Baca Halaman",
    stop_tts_btn   = "Hentikan",
    contrast_btn   = "Kontras Tinggi",
    cb_btn         = "Ramah Buta Warna"
  ),
  en = list(
    app_sub        = "Global Tourism Accessibility Information · Observatory",
    nav_overview   = "OVERVIEW",
    nav_desc       = "ANALYTICS",
    nav_heatmap    = "HEATMAP",
    nav_regresi    = "REGRESSION",
    nav_katalog    = "CATALOG",
    nav_metode     = "METHODOLOGY",
    nav_bisnis     = "OPPORTUNITIES",
    page_overview  = c("Executive Overview", "Access Horizon · 80 Global Destinations across Europe & Asia (1,200 Web Audits)"),
    page_desc      = c("Descriptive Analytics", "Cross-country comparison of 8 nations, 5 dimensions & summary statistics"),
    page_heatmap   = c("Heatmap Matrix", "Availability mapping of 15 accessibility indicators across 80 destinations"),
    page_regresi   = c("OLS Regression Analysis", "Inferential impact of digital channels, physical access & region on scores"),
    page_katalog   = c("Destination Catalog", "Explore 80 tourist destinations with official links & verification evidence"),
    page_metode    = c("Research Methodology", "UN CRPD Article 9 framework, 15 indicators & BT verification rules"),
    page_bisnis    = c("Inclusive Business Opportunities", "Data-driven business solutions addressing S1 (32.9%), T1 (35.4%), S3 (40.5%) & Web gaps"),
    kpi_dest       = "Total Destinations",
    kpi_country    = "Countries (4 EU · 4 Asia)",
    kpi_tests      = "Website Audits",
    kpi_gap        = "Europe vs Asia Gap",
    explore_title  = "Global Distribution Map & Country Explorer",
    explore_sub    = "Select a country or click a marker on the map to update the Landmark Showcase",
    gauge_tit      = "Global Compliance Index (N = 79 Valid)",
    gauge_sub      = "Out of 1,185 valid checks (1 site unverified / Forbidden)",
    tts_btn        = "Read Page",
    stop_tts_btn   = "Stop",
    contrast_btn   = "High Contrast",
    cb_btn         = "Colorblind-Safe"
  )
)

tr_negara_map <- c(
  "Prancis" = "France", "Inggris" = "United Kingdom", "Italia" = "Italy", "Spanyol" = "Spain",
  "Jepang" = "Japan", "Korea Selatan" = "South Korea", "Singapura" = "Singapore", "Indonesia" = "Indonesia"
)
tr_kat_map <- c(
  "Museum & Budaya" = "Museums & Culture",
  "Situs Sejarah & Monumen" = "Historical Sites & Monuments",
  "Taman Hiburan & Konservasi" = "Theme Parks & Wildlife",
  "Menara & Observasi" = "Towers & Observation",
  "Taman Kota & Kawasan Wisata" = "City Parks & Precincts"
)

hex2rgba <- function(hex, alpha = 0.25) {
  rgb <- col2rgb(hex)
  sprintf("rgba(%d,%d,%d,%.2f)", rgb[1], rgb[2], rgb[3], alpha)
}

`%||%` <- function(a, b) if (is.null(a)) b else a

# ==============================================================================
# 4. UI DESIGN (EXACT TOP PANORAMIC HERO HEADER + SYMMETRICAL FULL-WIDTH CARDS)
# ==============================================================================

ui <- fluidPage(
  title = "Access Horizon · Global Tourism Accessibility Information",
  theme = bs_theme(version = 5, primary = "#2B4C7E"),
  
  tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1.0"),
    tags$link(rel = "preconnect", href = "https://fonts.googleapis.com"),
    tags$link(rel = "preconnect", href = "https://fonts.gstatic.com", crossorigin = "anonymous"),
    tags$link(rel = "stylesheet", href = "https://fonts.googleapis.com/css2?family=DM+Sans:opsz,wght@9..40,400;9..40,500;9..40,700&family=Outfit:wght@600;700;800&display=swap"),
    tags$style(HTML("

      /* EXECUTIVE STEEL-SAPPHIRE, ALABASTER SLATE & TERRACOTTA GOLD PALETTE */
      :root {
        --bg-outer: #CBD5E1;
        --bg-shell: #F4F6F9;
        --bg-card: #FFFFFF;
        --header-bg: linear-gradient(135deg, #243B5E 0%, #31517E 55%, #42699C 100%);
        --pill-active-bg: linear-gradient(135deg, #F59E0B 0%, #FBBF24 100%);
        --pill-active-text: #1E293B;
        --text-main: #1E293B;
        --text-muted: #55657B;
        --border-subtle: rgba(37, 62, 99, 0.14);
        --shadow-card: 0 10px 26px -8px rgba(15, 23, 42, 0.08);
        --radius-card: 1.35rem;
      }

      body.dark-mode {
        --bg-outer: #0F172A;
        --bg-shell: #172136;
        --bg-card: #1E293B;
        --header-bg: linear-gradient(135deg, #16253D 0%, #22395C 60%, #2D4A73 100%);
        --pill-active-bg: linear-gradient(135deg, #F59E0B 0%, #FBBF24 100%);
        --pill-active-text: #1E293B;
        --text-main: #F8FAFC;
        --text-muted: #CBD5E1;
        --border-subtle: rgba(248, 250, 252, 0.14);
        --shadow-card: 0 16px 36px -8px rgba(0, 0, 0, 0.50);
      }

      body.high-contrast {
        --bg-outer: #000000 !important;
        --bg-shell: #000000 !important;
        --bg-card: #080808 !important;
        --text-main: #FFFFFF !important;
        --text-muted: #FDE047 !important;
        --border-subtle: #FACC15 !important;
      }
      body.high-contrast .featured-card,
      body.high-contrast .dest-grid-card,
      body.high-contrast .kpi-tile,
      body.high-contrast .country-showcase-panel {
        border: 2px solid #FACC15 !important;
        background: #000000 !important;
        color: #FFFFFF !important;
      }

      /* HIDE GOOGLE TRANSLATE FLOATING POPUPS & BADGE */
      .goog-te-banner-frame.skiptranslate,
      iframe.goog-te-banner-frame,
      body > .skiptranslate,
      .goog-te-gadget-icon,
      #goog-gt-tt,
      .goog-te-balloon-frame,
      .goog-te-spinner-pos,
      .VIpgJd-ZVi9od-aZ2wEe-wOHMyf,
      .VIpgJd-ZVi9od-aZ2wEe-OiiCO,
      .VIpgJd-ZVi9od-ORHb-OEVmcd,
      .VIpgJd-ZVi9od-xl07Ob-lTBxed,
      .goog-tooltip,
      .goog-tooltip:hover {
        display: none !important; visibility: hidden !important; opacity: 0 !important; width: 0 !important; height: 0 !important;
      }
      .goog-text-highlight { background-color: transparent !important; box-shadow: none !important; }
      body { top: 0px !important; position: static !important; }
      #google_translate_element { display: block; width: 100%; }
      .goog-te-gadget { font-size: 0 !important; color: transparent !important; }
      .goog-te-gadget .goog-te-combo {
        background: var(--bg-card); color: var(--text-main);
        border: 1px solid var(--border-subtle); border-radius: 0.6rem;
        padding: 0.4rem 0.6rem; font-size: 0.8rem !important; width: 100%; margin: 0 !important;
      }

      * { box-sizing: border-box; }
      body {
        background: var(--bg-outer);
        color: var(--text-main);
        font-family: 'DM Sans', sans-serif;
        margin: 0;
        padding: 0.55rem;
        height: 100vh;
        overflow: hidden;
      }
      h1, h2, h3, .brand-title, .hdr-page-title, .kpi-num { font-family: 'Outfit', sans-serif; }
      .container-fluid { padding: 0 !important; max-width: 1460px !important; margin: 0 auto !important; height: 100%; }

      /* OUTER SHELL FRAME: SIDEBAR KOMPAK TANPA GULIR + KONTEN KANAN GULIR MANDIRI */
      .app-frame {
        background: var(--bg-shell);
        border-radius: 1.65rem;
        padding: 0.75rem;
        height: calc(100vh - 1.1rem);
        overflow: hidden;
        box-shadow: 0 24px 60px -15px rgba(15, 23, 42, 0.16);
        border: 1px solid rgba(255,255,255,0.45);
        display: grid;
        grid-template-columns: 15.25rem minmax(0, 1fr);
        gap: 1rem;
        align-items: stretch;
        transition: grid-template-columns 0.25s ease;
      }
      .app-frame.sb-collapsed { grid-template-columns: 4.5rem minmax(0, 1fr); }
      body.dark-mode .app-frame { border-color: rgba(255,255,255,0.08); }

      /* LEFT EXECUTIVE STEEL-SAPPHIRE SIDEBAR (PAS TANPA GULIR, LENGKUNGAN MULUS MENYATU) */
      .ah-sidebar {
        background: var(--header-bg);
        border-radius: 1.35rem;
        padding: 0.75rem 0 0.5rem 0.72rem;
        color: #FFFFFF;
        border: none;
        box-shadow: none;
        display: flex;
        flex-direction: column;
        justify-content: space-between;
        gap: 0.3rem;
        height: 100%;
        overflow: hidden;
      }
      .ah-sidebar::-webkit-scrollbar, .sb-nav-list::-webkit-scrollbar { display: none; }
      .sb-top-brand {
        display: flex; align-items: center; justify-content: space-between; gap: 0.4rem;
        padding-bottom: 0.5rem;
        padding-right: 0.72rem;
        border-bottom: 1px solid rgba(255,255,255,0.16);
      }
      .ah-sidebar .hdr-brand { gap: 0.52rem; min-width: 0; }
      .ah-sidebar .sb-brand-txt { min-width: 0; }
      .ah-sidebar .hdr-logo-btn { width: 2.25rem; height: 2.25rem; }
      .ah-sidebar .brand-title { font-size: 1.24rem; line-height: 1.1; white-space: nowrap; letter-spacing: -0.01em; }
      .ah-sidebar .brand-sub   { font-size: 0.60rem; line-height: 1.25; margin-top: 0.1rem; }
      .sb-toggle-btn {
        width: 1.75rem; height: 1.75rem; border-radius: 0.55rem;
        background: rgba(255,255,255,0.14); border: 1px solid rgba(255,255,255,0.22);
        color: #FFFFFF; font-size: 0.78rem; font-weight: 800; cursor: pointer;
        display: inline-flex; align-items: center; justify-content: center; flex-shrink: 0;
        transition: all 0.18s;
      }
      .sb-toggle-btn:hover { background: rgba(255,255,255,0.28); }
      .sb-nav-list {
        display: flex; flex-direction: column; gap: 0.1rem;
        padding: 0.42rem 0 0.28rem;
        scrollbar-width: none; -ms-overflow-style: none;
      }
      .sb-nav-btn {
        position: relative;
        width: 100%;
        display: flex; align-items: center; gap: 0.58rem;
        background: transparent;
        color: rgba(255,255,255,0.88);
        border: none;
        border-radius: 1.1rem 0 0 1.1rem;
        padding: 0.37rem 0.82rem;
        font-size: 0.71rem;
        font-weight: 700;
        letter-spacing: 0.03em;
        cursor: pointer;
        text-align: left;
        transition: background 0.18s ease, color 0.18s ease;
        white-space: nowrap;
      }
      .sb-nav-btn svg { width: 15px; height: 15px; flex-shrink: 0; }
      .sb-nav-btn:hover { background: rgba(255,255,255,0.12); color: #FFFFFF; }
      .sb-nav-btn.active {
        background: var(--bg-shell);
        color: #243B5E;
        font-weight: 800;
        box-shadow: none;
      }
      .sb-nav-btn.active::before {
        content: '';
        position: absolute; right: 0; top: -16px;
        width: 16px; height: 16px;
        background: radial-gradient(circle at 0 0, transparent 15.6px, var(--bg-shell) 16.2px);
        pointer-events: none;
      }
      .sb-nav-btn.active::after {
        content: '';
        position: absolute; right: 0; bottom: -16px;
        width: 16px; height: 16px;
        background: radial-gradient(circle at 0 100%, transparent 15.6px, var(--bg-shell) 16.2px);
        pointer-events: none;
      }
      body.dark-mode .sb-nav-btn.active { color: #FDE68A; }
      .sb-bottom-stack { padding-right: 0.72rem; display: flex; flex-direction: column; gap: 0.38rem; }
      .sb-footer-card {
        position: relative;
        overflow: hidden;
        background: radial-gradient(circle at 92% 10%, rgba(251, 191, 36, 0.24) 0%, transparent 52%),
                    linear-gradient(155deg, rgba(15, 23, 42, 0.52) 0%, rgba(30, 58, 95, 0.72) 100%);
        border: 1px solid rgba(255, 255, 255, 0.22);
        border-radius: 1rem;
        padding: 0.62rem 0.68rem;
        font-size: 0.62rem;
        line-height: 1.3;
        color: rgba(255,255,255,0.92);
        box-shadow: 0 10px 22px -8px rgba(15, 23, 42, 0.45), inset 0 1px 0 rgba(255,255,255,0.22);
      }
      .sb-pro-head { display: flex; align-items: center; justify-content: space-between; gap: 0.45rem; margin-bottom: 0.38rem; }
      .sb-pro-icon-box {
        width: 1.65rem; height: 1.65rem; border-radius: 0.52rem;
        background: linear-gradient(135deg, #FEF08A 0%, #F59E0B 100%);
        color: #1E293B;
        display: inline-flex; align-items: center; justify-content: center; flex-shrink: 0;
        box-shadow: 0 4px 10px -2px rgba(245, 158, 11, 0.55);
      }
      .sb-pro-pill {
        background: rgba(251, 191, 36, 0.16);
        color: #FDE68A;
        border: 1px solid rgba(251, 191, 36, 0.42);
        border-radius: 99px;
        padding: 0.1rem 0.42rem;
        font-size: 0.54rem;
        font-weight: 800;
        letter-spacing: 0.05em;
      }
      .sb-pro-feats {
        display: flex; flex-direction: column; gap: 0.18rem;
        margin-bottom: 0.45rem;
        color: rgba(241, 245, 249, 0.90);
        font-size: 0.60rem;
      }
      .sb-pro-feat-row { display: flex; align-items: center; gap: 0.32rem; }
      .sb-pro-cta {
        width: 100%;
        background: linear-gradient(135deg, #FFFFFF 0%, #FEF3C7 100%);
        color: #1E293B; border: 1px solid rgba(255,255,255,0.9); border-radius: 0.65rem;
        padding: 0.36rem 0.65rem; font-size: 0.67rem; font-weight: 800;
        cursor: pointer; display: flex; align-items: center; justify-content: space-between;
        box-shadow: 0 6px 14px -4px rgba(15, 23, 42, 0.35);
        transition: transform 0.18s ease, box-shadow 0.18s ease, background 0.18s ease;
      }
      .sb-pro-cta:hover { transform: translateY(-1px); background: linear-gradient(135deg, #FEF08A 0%, #FBBF24 100%); box-shadow: 0 8px 18px -4px rgba(245, 158, 11, 0.5); }
      .sb-copyright-wrap {
        background: rgba(255, 255, 255, 0.10);
        border: 1px solid rgba(255, 255, 255, 0.16);
        border-radius: 0.85rem;
        padding: 0.38rem 0.45rem 0;
        text-align: center;
        overflow: hidden;
      }
      .sb-copyright-txt { font-size: 0.56rem; color: rgba(255,255,255,0.86); font-weight: 600; margin-bottom: 0.18rem; line-height: 1.25; }
      .app-frame.sb-collapsed .sb-brand-txt,
      .app-frame.sb-collapsed .sb-nav-lbl,
      .app-frame.sb-collapsed .sb-bottom-stack { display: none; }
      .app-frame.sb-collapsed .sb-top-brand { flex-direction: column; align-items: center; padding-right: 0; }
      .app-frame.sb-collapsed .ah-sidebar { padding-left: 0.45rem; }
      .app-frame.sb-collapsed .sb-nav-btn { justify-content: center; padding: 0.6rem; }
      .sb-rail-pro-btn {
        display: none; align-items: center; justify-content: center;
        width: 2.25rem; height: 2.25rem; margin: auto auto 0.25rem; border-radius: 0.75rem;
        background: linear-gradient(135deg, #FEF08A 0%, #F59E0B 100%);
        color: #1E293B; border: 1.5px solid rgba(255,255,255,0.85); cursor: pointer;
        box-shadow: 0 6px 14px rgba(15, 23, 42, 0.35); flex-shrink: 0;
      }
      .app-frame.sb-collapsed .sb-rail-pro-btn { display: inline-flex; }
      .app-frame.sb-collapsed .sb-nav-btn { justify-content: center; padding: 0.6rem; }
      .ah-main-pane { min-width: 0; height: 100%; overflow-y: auto; overflow-x: hidden; padding-right: 0.25rem; display: flex; flex-direction: column; scrollbar-width: thin; }

      /* COUNTRY SELECTOR STRIP ABOVE CARDS */
      .country-top-bar {
        background: radial-gradient(circle at 20% 20%, #FFFFFF 0%, #F4F7FA 100%);
        border: 1.5px solid rgba(255, 255, 255, 0.92);
        border-radius: 1.15rem;
        padding: 0.8rem 1.15rem;
        box-shadow: 0 10px 24px -8px rgba(36, 59, 94, 0.12), 0 3px 0 0 rgba(36, 59, 94, 0.06);
        display: flex; flex-wrap: wrap; align-items: center; justify-content: space-between; gap: 0.75rem;
      }
      body.dark-mode .country-top-bar { background: #1E293B; border-color: rgba(255,255,255,0.12); }

      /* COMPACT TOP PANORAMIC HERO HEADER IN RIGHT WORKSPACE */
      .top-hero-header {
        position: relative;
        z-index: 80;
        overflow: visible !important;
        background: var(--header-bg);
        border-radius: 1.45rem;
        padding: 1.05rem 1.45rem;
        color: #FFFFFF;
        margin-bottom: 1.25rem;
        border: 1px solid rgba(255,255,255,0.22);
        box-shadow: 0 14px 32px -12px rgba(30, 41, 59, 0.24);
      }
      .hdr-skyline-clip svg { transition: transform 0.7s ease; }
      .top-hero-header:hover .hdr-skyline-clip svg { transform: translateY(-3px) scale(1.015); }
      .hdr-skyline-bg {
        position: absolute;
        inset: 0;
        pointer-events: none;
        z-index: 1;
      }
      .hdr-top-row {
        position: relative; z-index: 90;
        display: grid;
        grid-template-columns: minmax(0, 1fr) auto;
        align-items: center;
        gap: 1rem;
      }
      .hdr-brand { display: flex; align-items: center; gap: 0.85rem; }
      .hdr-logo-btn {
        width: 3rem; height: 3rem; border-radius: 50%;
        background: linear-gradient(145deg, rgba(255,255,255,0.22), rgba(255,255,255,0.08));
        border: 1.5px solid rgba(255,255,255,0.42);
        box-shadow: 0 8px 20px -4px rgba(15, 23, 42, 0.28);
        display: flex; align-items: center; justify-content: center; flex-shrink: 0;
        transition: transform 0.25s ease;
      }
      .hdr-brand:hover .hdr-logo-btn { transform: rotate(-6deg) scale(1.06); }
      .brand-title { font-size: 1.12rem; font-weight: 800; color: #FFFFFF; line-height: 1.1; text-shadow: 0 2px 10px rgba(15, 23, 42, 0.35); }
      .brand-sub   { font-size: 0.72rem; color: rgba(255,255,255,0.92); margin-top: 0.14rem; font-weight: 500; text-shadow: 0 1px 6px rgba(15, 23, 42, 0.30); }

      .hdr-tools { display: flex; flex-wrap: nowrap; align-items: center; gap: 0.42rem; }

      /* SEARCH PILL INSIDE HEADER */
      .hdr-search-pill {
        display: inline-flex; align-items: center;
        background: rgba(255,255,255,0.18);
        border: 1px solid rgba(255,255,255,0.26);
        border-radius: 99px;
        padding: 0.2rem 0.35rem 0.2rem 0.78rem;
        gap: 0.28rem;
      }
      .hdr-search-input {
        background: transparent; border: none; outline: none;
        color: #FFFFFF; font-size: 0.68rem; width: 10.1rem; font-family: inherit; font-weight: 500;
      }
      .hdr-search-input::placeholder { color: rgba(255,255,255,0.72); }
      .hdr-circle-btn {
        width: 2.25rem; height: 2.25rem; border-radius: 50%;
        background: rgba(255,255,255,0.18);
        border: 1px solid rgba(255,255,255,0.26);
        color: #FFFFFF;
        display: inline-flex; align-items: center; justify-content: center;
        cursor: pointer; transition: all 0.18s; padding: 0;
      }
      .hdr-circle-btn:hover { background: rgba(255,255,255,0.28); transform: translateY(-2px); color: #FFFFFF; }
      .hdr-circle-btn.active-btn { background: var(--pill-active-bg); color: var(--pill-active-text); border-color: transparent; }

      /* BOTTOM ROW OF HEADER: LOCKED 2-COLUMN GRID SO TABS NEVER JUMP POSITION ACROSS PAGES */
      .hdr-bottom-row {
        position: relative; z-index: 2;
        display: grid;
        grid-template-columns: minmax(0, 1fr) auto;
        align-items: end;
        gap: 1.15rem;
      }
      .hdr-page-title { font-size: 1.95rem; font-weight: 800; color: #FFFFFF; line-height: 1.12; letter-spacing: -0.02em; text-shadow: 0 2px 12px rgba(15, 23, 42, 0.35); }
      .hdr-page-sub   { font-size: 0.78rem; color: rgba(255,255,255,0.90); margin-top: 0.25rem; font-weight: 500; text-shadow: 0 1px 6px rgba(15, 23, 42, 0.30); }

      .hdr-nav-group {
        display: inline-flex; flex-wrap: nowrap; align-items: center; gap: 0.3rem;
        background: rgba(15, 23, 42, 0.24);
        padding: 0.3rem;
        border-radius: 0.95rem;
        border: 1px solid rgba(255,255,255,0.18);
      }
      .hdr-nav-pill {
        background: rgba(255,255,255,0.10);
        color: rgba(255,255,255,0.92);
        border: none;
        border-radius: 0.7rem;
        padding: 0.48rem 0.78rem;
        font-size: 0.7rem;
        font-weight: 700;
        letter-spacing: 0.04em;
        cursor: pointer;
        transition: all 0.2s ease;
        white-space: nowrap;
      }
      .hdr-nav-pill:hover { background: rgba(255,255,255,0.22); color: #FFFFFF; }
      .hdr-nav-pill.active {
        background: var(--pill-active-bg);
        color: var(--pill-active-text);
        font-weight: 800;
        box-shadow: 0 4px 12px rgba(245, 158, 11, 0.32);
      }

      /* DROPDOWNS INSIDE HEADER (must overflow top-hero-header & float above nav pills!) */
      .hdr-dropdown-wrap { position: relative; display: inline-block; z-index: 95; }
      .hdr-popover {
        display: none; position: absolute; top: calc(100% + 0.55rem); right: 0; min-width: 16rem;
        background: var(--bg-card); color: var(--text-main);
        border: 1px solid var(--border-subtle); border-radius: 1rem;
        box-shadow: 0 22px 48px rgba(15, 23, 42, 0.28); padding: 0.7rem; z-index: 99999; text-align: left;
      }
      .hdr-popover.show { display: block; }
      .hdr-skyline-clip { position: absolute; inset: 0; border-radius: 1.45rem; overflow: hidden; pointer-events: none; z-index: 1; }

      /* DISABLE DEFAULT SHINYCSSLOADERS DOTS SO ONLY ONE CLEAN CENTERED WHEELCHAIR LOADER APPEARS */
      .shiny-spinner-output-container { position: relative; min-height: 4.5rem; width: 100%; }
      .split > .shiny-spinner-output-container { display: flex; flex-direction: column; height: 100%; border-radius: var(--radius-card); overflow: hidden; }
      .split > .shiny-spinner-output-container > .shiny-html-output { flex: 1; display: flex; flex-direction: column; }
      .split > .shiny-spinner-output-container > .shiny-html-output > .country-showcase-panel { flex: 1; }
      .shiny-spinner-output-container .load-container { display: none !important; }
      @keyframes ahSpinRing { to { transform: rotate(360deg); } }
      @keyframes ahWheelRoll {
        0%, 100% { transform: rotate(-10deg) scale(1); }
        50% { transform: rotate(12deg) scale(1.08); }
      }

      /* 3-SECOND IN-CARD DEAD-CENTER DISABILITY WHEELCHAIR LOADER */
      .ah-box-loader {
        position: absolute;
        inset: 0;
        z-index: 45;
        display: flex;
        flex-direction: column;
        align-items: center;
        justify-content: center;
        gap: 0.65rem;
        background: rgba(255, 252, 246, 0.82);
        border-radius: inherit;
        pointer-events: none;
        opacity: 1;
        transition: opacity 0.14s ease;
      }
      .ah-box-loader.tall-box { justify-content: flex-start; padding-top: 8.5rem; }
      body.dark-mode .ah-box-loader { background: rgba(23, 33, 54, 0.88); }
      .ah-box-loader.fade-out { opacity: 0; }
      .ah-box-stage {
        position: relative;
        width: 3.7rem; height: 3.7rem;
        display: flex; align-items: center; justify-content: center;
      }
      .ah-box-ring {
        position: absolute; inset: 0; border-radius: 50%;
        border: 3.5px solid rgba(43, 76, 126, 0.16);
        border-top-color: #2B4C7E;
        border-right-color: #F59E0B;
        background: radial-gradient(circle, rgba(255,255,255,0.96) 0%, rgba(248,250,252,0.88) 100%);
        box-shadow: 0 10px 24px -6px rgba(36, 59, 94, 0.24);
        animation: ahSpinRing 0.9s linear infinite;
      }
      .ah-box-icon {
        position: relative; z-index: 2;
        display: flex; align-items: center; justify-content: center;
        animation: ahWheelRoll 1.4s ease-in-out infinite;
      }
      .ah-box-lbl {
        font-size: 0.74rem; font-weight: 800; color: #243B5E;
        background: rgba(255,255,255,0.92); padding: 0.25rem 0.7rem; border-radius: 99px;
        box-shadow: 0 4px 12px rgba(15,23,42,0.08);
      }
      body.dark-mode .ah-box-lbl { background: rgba(30,41,59,0.92); color: #F8FAFC; }

      /* CLEAN CONTAINED DATATABLES INSIDE CARDS */
      table.dataTable { width: 100% !important; margin: 0 !important; border-collapse: collapse !important; border-radius: 0.75rem; overflow: hidden; }
      table.dataTable thead th {
        background: rgba(37, 62, 99, 0.08) !important; color: var(--text-main) !important;
        font-size: 0.78rem !important; font-weight: 800 !important; padding: 0.62rem 0.65rem !important;
        border-bottom: 1.5px solid rgba(37, 62, 99, 0.14) !important; white-space: nowrap;
      }
      table.dataTable tbody td {
        font-size: 0.8rem !important; padding: 0.58rem 0.65rem !important;
        border-bottom: 1px solid rgba(148, 163, 184, 0.18) !important; white-space: nowrap;
      }
      .dataTables_wrapper { width: 100% !important; overflow-x: auto; }

      .lang-opt-btn {
        width: 100%; text-align: left; background: transparent; color: var(--text-main);
        border: none; border-radius: 0.65rem; padding: 0.48rem 0.68rem;
        font-size: 0.82rem; font-weight: 700; display: flex; align-items: center; justify-content: space-between; cursor: pointer;
      }
      .lang-opt-btn:hover { background: rgba(13, 148, 136, 0.12); color: #0D9488; }

      /* CLEAN CARDS & GRIDS (ZERO OVERFLOW!) */
      .stack { display: flex; flex-direction: column; gap: 1.25rem; min-width: 0 !important; }
      .split { display: grid; gap: 1.25rem; align-items: stretch; min-width: 0; }
      .split > *, .kpi-grid > *, .catalog-grid > *, .pricing-grid > *, .featured-card { min-width: 0 !important; max-width: 100%; }
      .sp-6-6 { grid-template-columns: minmax(0, 1fr) minmax(0, 1fr); }
      .sp-7-5 { grid-template-columns: minmax(0, 7fr) minmax(0, 5fr); }
      .kpi-grid { display: grid; gap: 1rem; grid-template-columns: repeat(4, minmax(0, 1fr)); }

      .featured-card {
        position: relative;
        overflow: hidden;
        background: radial-gradient(circle at 50% 32%, #FFFDF8 0%, #F9EFE0 72%, #EFE0C6 100%);
        border-radius: var(--radius-card);
        padding: 1.35rem 1.45rem;
        border: 1.5px solid rgba(255, 255, 255, 0.92);
        box-shadow: 0 16px 32px -10px rgba(36, 59, 94, 0.14), 0 5px 0 0 rgba(36, 59, 94, 0.08), inset 0 2px 3px rgba(255, 255, 255, 0.95);
        color: var(--text-main);
        transition: transform 0.22s ease, box-shadow 0.22s ease;
      }
      .featured-card:hover {
        transform: translateY(-3px);
        box-shadow: 0 22px 40px -12px rgba(36, 59, 94, 0.20), 0 6px 0 0 rgba(36, 59, 94, 0.11), inset 0 2px 4px rgba(255, 255, 255, 1);
      }
      .card-cool-petrol {
        background: radial-gradient(circle at 80% 20%, #F7FAFF 0%, #E6EFFA 68%, #D4E3F4 100%) !important;
      }
      .card-soft-coral {
        background: linear-gradient(145deg, #FFF7F4 0%, #FBE5DC 65%, #F6D2C4 100%) !important;
      }
      .card-mint-sage {
        background: radial-gradient(circle at 20% 20%, #F5FBF8 0%, #E2F1EA 72%, #CEE6DC 100%) !important;
      }
      body.dark-mode .featured-card {
        background: radial-gradient(circle at 50% 30%, #26235A 0%, #1B1842 100%) !important;
        border-color: rgba(250, 204, 21, 0.18) !important;
        box-shadow: 0 18px 34px -10px rgba(0, 0, 0, 0.55), 0 5px 0 0 rgba(15, 14, 46, 0.8), inset 0 1px 2px rgba(255, 255, 255, 0.12) !important;
      }
      body.dark-mode .card-soft-coral {
        background: linear-gradient(145deg, #2D1F38 0%, #1F162A 100%) !important;
      }
      body.dark-mode .card-mint-sage {
        background: radial-gradient(circle at 20% 20%, #1A2F3D 0%, #13222E 100%) !important;
      }

      /* INNER NESTED TINTED PANEL (Blueberry Card Ingredients Box Inspiration!) */
      .inner-soft-box {
        background: rgba(255, 255, 255, 0.58);
        border: 1px solid rgba(255, 255, 255, 0.85);
        border-radius: 1rem;
        padding: 0.85rem 1rem;
        box-shadow: inset 0 1px 3px rgba(38, 84, 109, 0.06);
      }
      body.dark-mode .inner-soft-box {
        background: rgba(9, 20, 26, 0.45);
        border-color: rgba(255, 255, 255, 0.08);
      }

      /* 3D CIRCULAR SPOTLIGHT PEDESTAL & FLOATING THUMBNAIL (Nike Shoe + Coral Card Inspiration!) */
      .spotlight-circle-badge {
        width: 3.1rem; height: 3.1rem; border-radius: 50%;
        background: radial-gradient(circle at 35% 30%, #FFFFFF 0%, #FDE68A 70%, #F59E0B 100%);
        border: 2px solid #FFFFFF;
        box-shadow: 0 10px 22px -6px rgba(234, 88, 12, 0.35), inset 0 -3px 6px rgba(217, 119, 6, 0.25);
        display: inline-flex; align-items: center; justify-content: center; flex-shrink: 0;
      }
      .thumb-3d-float {
        width: 2.85rem; height: 2.85rem; border-radius: 0.85rem;
        background: linear-gradient(145deg, #FFFFFF, #FFF3DC);
        border: 2px solid #FFFFFF;
        box-shadow: 0 10px 20px -5px rgba(38, 84, 109, 0.28), 0 3px 0 rgba(245, 158, 11, 0.25);
        display: inline-flex; align-items: center; justify-content: center; flex-shrink: 0;
        transform: rotate(-3deg);
        transition: transform 0.2s ease;
      }
      .featured-card:hover .thumb-3d-float { transform: rotate(0deg) scale(1.06); }

      /* 3D GLOSSY & BEVELED KPI CARDS */
      .kpi-tile {
        position: relative; overflow: hidden; display: flex; align-items: center; gap: 0.85rem; color: #FFFFFF;
        border-radius: 1.25rem; padding: 1.15rem 1.25rem;
        border: 1px solid rgba(255, 255, 255, 0.32);
        box-shadow: 0 14px 26px -8px rgba(22, 38, 48, 0.28), 0 5px 0 0 rgba(0, 0, 0, 0.14), inset 0 2px 3px rgba(255, 255, 255, 0.38);
        transition: transform 0.2s ease, box-shadow 0.2s ease;
      }
      .kpi-tile:hover {
        transform: translateY(-3px);
        box-shadow: 0 18px 32px -8px rgba(22, 38, 48, 0.36), 0 7px 0 0 rgba(0, 0, 0, 0.16), inset 0 2px 4px rgba(255, 255, 255, 0.48);
      }
      .kpi-bg-art { position: absolute; right: 0.15rem; bottom: -0.15rem; opacity: 0.38; pointer-events: none; filter: drop-shadow(0 4px 6px rgba(0,0,0,0.25)); }
      .kpi-teal   { background: linear-gradient(135deg, #253E63, #3B6093); }
      .kpi-blue   { background: linear-gradient(135deg, #B84A32, #D4654B); }
      .kpi-amber  { background: linear-gradient(135deg, #B47B1E, #D99B2B); }
      .kpi-rose   { background: linear-gradient(135deg, #1E6B5C, #2E8B78); }
      .kpi-icon   { width: 2.75rem; height: 2.75rem; border-radius: 0.85rem; background: rgba(255,255,255,0.20); display: flex; align-items: center; justify-content: center; flex-shrink: 0; }
      .kpi-num    { font-size: 1.55rem; font-weight: 800; line-height: 1.1; }
      .kpi-lbl    { font-size: 0.74rem; opacity: 0.94; margin-top: 0.15rem; font-weight: 600; }

      .chip-row { display: flex; flex-wrap: wrap; gap: 0.5rem; }
      .country-pill-chip {
        background: var(--bg-shell); color: var(--text-main); border: 1px solid var(--border-subtle);
        border-radius: 99px; padding: 0.4rem 0.85rem; font-size: 0.78rem; font-weight: 700;
        cursor: pointer; display: inline-flex; align-items: center; gap: 0.4rem; transition: all 0.2s;
      }
      .country-pill-chip:hover { border-color: #2B4C7E; }
      .country-pill-chip.active { background: #2B4C7E; color: #FFFFFF; border-color: #2B4C7E; }

      .country-showcase-panel {
        background: radial-gradient(circle at 50% 42%, #FFFDF8 0%, #F9EFE0 72%, #EFE0C6 100%);
        border: 1.5px solid rgba(255, 255, 255, 0.92);
        border-radius: var(--radius-card);
        overflow: hidden; display: flex; flex-direction: column; justify-content: space-between;
        box-shadow: 0 16px 32px -10px rgba(36, 59, 94, 0.15), 0 5px 0 0 rgba(36, 59, 94, 0.08), inset 0 2px 4px rgba(255,255,255,0.95);
        transition: transform 0.22s ease;
      }
      .country-showcase-panel:hover { transform: translateY(-3px); }
      body.dark-mode .country-showcase-panel {
        background: radial-gradient(circle at 50% 35%, #26235A 0%, #1B1842 100%);
        border-color: rgba(250, 204, 21, 0.18);
      }
      .landmark-hero-box { position: relative; height: 12.25rem; width: 100%; overflow: hidden; }
      .landmark-hero-box svg { transition: transform 0.65s ease; }
      .country-showcase-panel:hover .landmark-hero-box svg { transform: scale(1.04); }
      @keyframes driftCloud {
        0%, 100% { transform: translateX(-8px); }
        50% { transform: translateX(10px); }
      }
      @keyframes pulseGlow {
        0%, 100% { transform: scale(1); opacity: 0.55; }
        50% { transform: scale(1.16); opacity: 0.85; }
      }
      @keyframes waterFlow {
        0% { transform: translateY(-1px); opacity: 0.45; }
        50% { transform: translateY(2px); opacity: 0.92; }
        100% { transform: translateY(-1px); opacity: 0.45; }
      }
      @keyframes birdFly {
        0%, 100% { transform: translate(0px, 0px); }
        50% { transform: translate(16px, -6px); }
      }
      @keyframes birdFlySlow {
        0%, 100% { transform: translate(0px, 0px); }
        50% { transform: translate(-14px, -5px); }
      }
      @keyframes treeSway {
        0%, 100% { transform: scale(1) translateY(0px); }
        50% { transform: scale(1.025) translateY(-1.5px); }
      }
      .anim-cloud  { animation: driftCloud 7.5s ease-in-out infinite; }
      .anim-sun    { animation: pulseGlow 4.2s ease-in-out infinite; transform-box: fill-box; transform-origin: center; }
      .anim-water  { animation: waterFlow 2.6s ease-in-out infinite; }
      .anim-bird   { animation: birdFly 5.2s ease-in-out infinite; }
      .anim-bird-2 { animation: birdFlySlow 6.4s ease-in-out infinite; }
      .anim-sway   { animation: treeSway 4.8s ease-in-out infinite; transform-box: fill-box; transform-origin: bottom center; }
      .footer-monument { transition: all 0.28s cubic-bezier(0.22, 1, 0.36, 1); transform-box: fill-box; transform-origin: bottom center; }
      .footer-monument:hover { transform: translateY(-8px) scale(1.06); filter: drop-shadow(0 8px 14px rgba(99, 102, 241, 0.28)); }
      .landmark-overlay {
        position: absolute; inset: 0; background: linear-gradient(180deg, rgba(0,0,0,0.06) 35%, rgba(0,0,0,0.75) 100%);
        padding: 1rem 1.2rem; display: flex; flex-direction: column; justify-content: space-between; color: #FFFFFF;
      }

      .a11y-prof-btn {
        flex: 1; min-width: 11rem;
        background: linear-gradient(145deg, #FFFFFF, #FFF4E2);
        border: 1.5px solid rgba(255,255,255,0.9);
        border-radius: 1rem; padding: 0.85rem 1rem; text-align: left; cursor: pointer;
        display: flex; align-items: center; gap: 0.75rem; color: var(--text-main);
        box-shadow: 0 8px 18px -6px rgba(49, 46, 129, 0.12), 0 3px 0 rgba(49, 46, 129, 0.06);
        transition: all 0.2s ease;
      }
      body.dark-mode .a11y-prof-btn { background: #26235A; border-color: rgba(255,255,255,0.1); }
      .a11y-prof-btn:hover { border-color: #EA580C; transform: translateY(-2px); }
      .a11y-prof-btn.active {
        background: linear-gradient(135deg, #253E63 0%, #3B6093 100%);
        color: #FFFFFF; border-color: transparent;
        box-shadow: 0 12px 24px -8px rgba(37, 62, 99, 0.35), 0 4px 0 rgba(30, 41, 59, 0.35);
      }
      .a11y-prof-btn.active svg { stroke: #FACC15; }

      .catalog-grid { display: grid; gap: 1.25rem; grid-template-columns: repeat(auto-fill, minmax(min(100%, 18.5rem), 1fr)); }
      .dest-grid-card {
        position: relative;
        background: radial-gradient(circle at 50% 45%, #FFFDF9 0%, #FFF5E5 75%, #FDE8C9 100%);
        border-radius: 1.25rem; overflow: hidden;
        border: 1.5px solid rgba(255, 255, 255, 0.9);
        box-shadow: 0 14px 28px -8px rgba(38, 84, 109, 0.14), 0 4px 0 0 rgba(38, 84, 109, 0.07);
        display: flex; flex-direction: column; justify-content: space-between;
        transition: transform 0.22s ease, box-shadow 0.22s ease;
      }
      .dest-grid-card:hover { transform: translateY(-4px); box-shadow: 0 20px 36px -10px rgba(38, 84, 109, 0.22), 0 6px 0 0 rgba(234, 88, 12, 0.15); }
      body.dark-mode .dest-grid-card { background: radial-gradient(circle at 50% 35%, #1B3442 0%, #142732 100%); border-color: rgba(250, 204, 21, 0.16); }
      .dest-card-banner { padding: 0.72rem 1.1rem; color: #FFFFFF; display: flex; justify-content: space-between; align-items: center; }
      .dest-card-body { padding: 1.05rem 1.15rem 1.15rem; display: flex; flex-direction: column; justify-content: space-between; flex: 1; }

      .dim-bars { display: grid; grid-template-columns: repeat(5, minmax(0, 1fr)); gap: 0.35rem; margin-top: 0.65rem; }
      .dim-track { height: 0.42rem; background: rgba(148,163,184,0.25); border-radius: 99px; overflow: hidden; }
      .dim-fill { height: 100%; border-radius: 99px; }
      .dim-lbl { font-size: 0.65rem; color: var(--text-muted); margin-top: 0.25rem; display: flex; justify-content: space-between; }

      .btn-open-detail {
        background: rgba(255,255,255,0.8); color: var(--text-main); border: 1px solid rgba(67,56,202,0.18);
        border-radius: 0.8rem; padding: 0.55rem 0.85rem; font-size: 0.78rem; font-weight: 700; width: 100%; margin-top: 0.8rem;
        cursor: pointer; display: inline-flex; align-items: center; justify-content: center; gap: 0.4rem;
        box-shadow: 0 4px 10px -2px rgba(49,46,129,0.08), 0 2px 0 rgba(49,46,129,0.08);
        transition: all 0.2s;
      }
      body.dark-mode .btn-open-detail { background: rgba(15,14,46,0.55); border-color: rgba(255,255,255,0.12); }
      .btn-open-detail:hover { background: #2B4C7E; color: #FFFFFF; border-color: #2B4C7E; transform: translateY(-1px); }

      .pricing-grid { display: grid; gap: 1rem; grid-template-columns: repeat(auto-fit, minmax(min(100%, 15.5rem), 1fr)); }
      .pricing-card {
        position: relative;
        background: radial-gradient(circle at 50% 25%, #FFFFFF 0%, #F8FAFC 100%);
        border: 1.5px solid rgba(43, 76, 126, 0.14); border-radius: 1.15rem; padding: 1.25rem;
        display: flex; flex-direction: column; justify-content: space-between;
        box-shadow: 0 12px 26px -10px rgba(15, 23, 42, 0.12);
        transition: transform 0.2s ease, box-shadow 0.2s ease, border-color 0.2s ease;
      }
      .pricing-card:hover { transform: translateY(-3px); box-shadow: 0 18px 34px -10px rgba(36, 59, 94, 0.20); border-color: #2B4C7E; }
      body.dark-mode .pricing-card { background: radial-gradient(circle at 50% 30%, #1E293B 0%, #151E2E 100%); border-color: rgba(250,204,21,0.16); }
      .pricing-card.featured-pro {
        border: 2px solid #0D9488;
        background: linear-gradient(155deg, #F0FDFA 0%, #ECFDF5 100%);
        box-shadow: 0 14px 30px -10px rgba(13, 148, 136, 0.22);
      }
      body.dark-mode .pricing-card.featured-pro { background: linear-gradient(145deg, #163034 0%, #0F2326 100%); }
      .btn-upgrade-cta {
        width: 100%; background: #2B4C7E; color: #FFFFFF; border: none; border-radius: 0.75rem;
        padding: 0.58rem 0.85rem; font-size: 0.8rem; font-weight: 800; cursor: pointer; transition: all 0.2s;
      }
      .btn-upgrade-cta:hover { background: #0D9488; color: #FFFFFF; }

      .rank-row {
        display: flex; align-items: center; justify-content: space-between; padding: 0.55rem 0.7rem;
        border-bottom: 1px solid var(--border-subtle); cursor: pointer; border-radius: 0.75rem;
      }
      .rank-row:last-child { border-bottom: none; }
      .rank-row:hover { background: rgba(13,148,136,0.08); }

      /* INTERACTIVE WEATHER-STYLE FULL-BLEED MAP STAGE */
      .map-stage-wrap {
        position: relative;
        margin-top: 0.7rem;
        border-radius: 1.15rem;
        overflow: hidden;
        background: linear-gradient(135deg, #2D8BC9 0%, #44ADE3 55%, #5AC0EE 100%);
        box-shadow: 0 14px 28px -10px rgba(37, 62, 99, 0.25), inset 0 1px 0 rgba(255,255,255,0.35);
      }
      body.dark-mode .map-stage-wrap {
        background: linear-gradient(135deg, #162B47 0%, #1E3B61 100%);
      }
      .map-stage-wrap .js-plotly-plot, .map-stage-wrap .plotly { cursor: grab !important; }
      .map-stage-wrap .js-plotly-plot:active { cursor: grabbing !important; }
      .map-float-card {
        position: absolute; left: 0.9rem; bottom: 0.9rem; z-index: 6;
        background: rgba(255, 255, 255, 0.96);
        color: #1E293B;
        border-radius: 0.95rem;
        padding: 0.55rem 0.9rem;
        box-shadow: 0 10px 24px -6px rgba(15, 23, 42, 0.28);
        border: 1px solid rgba(255,255,255,0.9);
        display: flex; align-items: center; gap: 0.75rem;
        pointer-events: none;
      }
      body.dark-mode .map-float-card { background: rgba(30, 41, 59, 0.94); color: #F8FAFC; border-color: rgba(255,255,255,0.14); }
      .map-zoom-dock {
        position: absolute; right: 0.85rem; bottom: 0.85rem; z-index: 6;
        display: flex; flex-direction: column; align-items: center; gap: 0.45rem;
      }
      .map-zoom-pill {
        display: flex; flex-direction: column;
        background: linear-gradient(180deg, #FB923C 0%, #EA580C 100%);
        border-radius: 99px;
        padding: 0.2rem;
        box-shadow: 0 8px 18px -4px rgba(234, 88, 12, 0.45);
      }
      .map-zoom-btn {
        width: 1.85rem; height: 1.85rem; border: none; background: transparent;
        color: #FFFFFF; font-size: 1rem; font-weight: 800; line-height: 1;
        cursor: pointer; border-radius: 50%; display: flex; align-items: center; justify-content: center;
        transition: background 0.15s;
      }
      .map-zoom-btn:hover { background: rgba(255,255,255,0.22); }
      .map-reset-btn {
        width: 2.15rem; height: 2.15rem; border-radius: 50%;
        background: rgba(255,255,255,0.96); color: #1E293B; border: none;
        box-shadow: 0 6px 14px -3px rgba(15, 23, 42, 0.24);
        cursor: pointer; display: flex; align-items: center; justify-content: center;
        transition: transform 0.18s;
      }
      .map-reset-btn:hover { transform: scale(1.08); color: #EA580C; }

      /* SCENIC SKYLINE FOOTER (User Image #2 Inspiration!) */
      .scenic-footer {
        margin-top: 2rem;
        padding-top: 1.25rem;
        border-top: 1px solid var(--border-subtle);
        text-align: center;
      }
      .footer-copy { font-size: 0.75rem; color: var(--text-muted); margin-bottom: 0.35rem; font-weight: 600; }

      body.dark-mode table.dataTable thead th { background: #1E293B !important; color: #F8FAFC !important; border-bottom-color: #334155 !important; }
      body.dark-mode table.dataTable tbody td { background: #151E24 !important; color: #E2E8F0 !important; border-color: #1E293B !important; }
      body.dark-mode .form-control, body.dark-mode .form-select, body.dark-mode .selectize-input { background: #1E293B !important; color: #F8FAFC !important; border-color: #334155 !important; }
      body.dark-mode .modal-content { background: #151E24 !important; color: #F8FAFC !important; border: 1px solid #334155 !important; }

      /* GLOBAL MODAL / POPUP CENTERING & CLEAN SCROLL (BERLAKU UNTUK SEMUA POPUP) */
      .modal { padding: 0.75rem !important; overflow: hidden !important; }
      .modal-dialog {
        margin: 0 auto !important;
        max-width: min(900px, 94vw) !important;
        min-height: calc(100vh - 1.5rem) !important;
        min-height: calc(100dvh - 1.5rem) !important;
        display: flex !important;
        align-items: center !important;
        pointer-events: none;
      }
      .modal-content {
        width: 100% !important;
        max-height: calc(100vh - 2rem) !important;
        max-height: calc(100dvh - 2rem) !important;
        display: flex !important;
        flex-direction: column !important;
        border-radius: 1.25rem !important;
        border: 1px solid rgba(255,255,255,0.6) !important;
        overflow: hidden !important;
        pointer-events: auto;
        box-shadow: 0 24px 60px rgba(15, 23, 42, 0.35) !important;
      }
      .modal-header { padding: 0.85rem 1.25rem !important; flex-shrink: 0 !important; border-bottom: 1px solid var(--border-subtle) !important; }
      .modal-body {
        flex: 1 1 auto !important;
        overflow-y: auto !important;
        overflow-x: hidden !important;
        padding: 0.9rem 1.25rem !important;
        -webkit-overflow-scrolling: touch;
      }
      .modal-footer { padding: 0.65rem 1.25rem !important; flex-shrink: 0 !important; border-top: 1px solid var(--border-subtle) !important; }
      .modal-body table.dataTable { width: 100% !important; }
      .modal-body table.dataTable td, .modal-body table.dataTable th {
        white-space: normal !important; word-break: break-word; font-size: 0.78rem; vertical-align: top;
      }

      .sb-pro-mobile-btn { display: none; }
      .mobile-foot-bar { display: none; }

      /* TALL VIEWPORTS / DESKTOP MODE ON PHONE: KEEP SIDEBAR ITEMS COMPACT WITHOUT HUGE EMPTY BLUE GAP */
      @media (min-height: 980px) {
        .ah-sidebar { justify-content: flex-start; gap: 1rem; }
        .sb-bottom-stack { margin-top: 1.25rem; }
      }

      @media (max-width: 1120px) {
        .app-frame { grid-template-columns: 14.25rem minmax(0, 1fr); }
        .hdr-top-row { grid-template-columns: 1fr; align-items: stretch; }
        .hdr-tools { flex-wrap: wrap; }
      }
      @media (max-width: 1024px) { .kpi-grid { grid-template-columns: repeat(2, minmax(0, 1fr)); } }
      @media (max-width: 820px) {
        .anim-cloud, .anim-sun, .anim-water, .anim-bird, .anim-bird-2, .anim-sway { animation: none !important; }
        html, body { height: 100vh !important; height: 100dvh !important; overflow: hidden !important; padding: 0.32rem; }
        .container-fluid { height: 100% !important; }
        .app-frame {
          height: calc(100vh - 0.64rem); height: calc(100dvh - 0.64rem);
          overflow: hidden;
          grid-template-columns: 3.45rem minmax(0, 1fr) !important;
          padding: 0.45rem; gap: 0.55rem; border-radius: 1.15rem;
        }
        .ah-sidebar {
          height: 100%; overflow: hidden; justify-content: space-between;
          padding: 0.6rem 0 0.55rem 0.35rem; border-radius: 1.05rem;
        }
        .ah-main-pane { height: 100%; overflow-y: auto; overflow-x: hidden; padding-right: 0.1rem; -webkit-overflow-scrolling: touch; }
        .app-frame:not(.sb-mobile-open) .sb-brand-txt,
        .app-frame:not(.sb-mobile-open) .sb-nav-lbl,
        .app-frame:not(.sb-mobile-open) .sb-bottom-stack { display: none; }
        .app-frame:not(.sb-mobile-open) .sb-top-brand { flex-direction: column; align-items: center; gap: 0.42rem; padding-right: 0.35rem; padding-bottom: 0.5rem; }
        .app-frame:not(.sb-mobile-open) .ah-sidebar .hdr-logo-btn { width: 2.05rem; height: 2.05rem; }
        .app-frame:not(.sb-mobile-open) .sb-toggle-btn { width: 1.65rem; height: 1.65rem; font-size: 0.72rem; }
        .app-frame:not(.sb-mobile-open) .sb-nav-list { padding: 0.45rem 0; gap: 0.18rem; }
        .app-frame:not(.sb-mobile-open) .sb-nav-btn { justify-content: center; padding: 0.56rem 0.35rem; border-radius: 0.95rem 0 0 0.95rem; }
        .app-frame:not(.sb-mobile-open) .sb-rail-pro-btn { display: inline-flex; margin: 0 auto 0.2rem; }
        .app-frame.sb-mobile-open .ah-sidebar {
          position: fixed; left: 0.45rem; top: 0.45rem; bottom: 0.45rem;
          width: 15.25rem; height: auto; z-index: 9999;
          padding: 0.75rem 0 0.65rem 0.72rem;
          justify-content: flex-start; gap: 0.75rem; overflow-y: auto;
          box-shadow: 0 24px 60px rgba(15, 23, 42, 0.48);
        }
        .app-frame.sb-mobile-open .sb-bottom-stack { margin-top: auto; }
        .app-frame.sb-mobile-open .sb-rail-pro-btn { display: none; }
        .top-hero-header { padding: 0.78rem 0.85rem; border-radius: 1.05rem; margin-bottom: 0.78rem; }
        .hdr-page-title { font-size: 1.22rem; line-height: 1.18; }
        .hdr-page-sub   { font-size: 0.68rem; line-height: 1.32; }
        .stack { gap: 0.75rem; }
        .sp-6-6, .sp-7-5 { grid-template-columns: 1fr !important; gap: 0.75rem; }
        .featured-card { padding: 0.85rem !important; border-radius: 1.05rem !important; }
        .featured-card .shiny-input-container { width: 100% !important; max-width: 100% !important; margin-bottom: 0.2rem; }
        .kat-filter-group { width: 100%; display: grid !important; grid-template-columns: 1fr 1fr; gap: 0.5rem !important; }
      }
      @media (max-width: 640px) {
        .hdr-dropdown-wrap { position: static; }
        .hdr-popover { left: 0; right: 0; width: 100%; min-width: 0; top: calc(100% + 0.45rem); }
        .map-float-card { left: 0.45rem; bottom: 0.45rem; padding: 0.35rem 0.55rem; gap: 0.4rem; border-radius: 0.72rem; }
        .map-float-card > div:first-child { font-size: 0.98rem !important; }
        .map-zoom-dock { right: 0.4rem; bottom: 0.4rem; gap: 0.26rem; }
        .map-zoom-btn { width: 1.55rem; height: 1.55rem; font-size: 0.88rem; }
        .map-reset-btn { width: 1.78rem; height: 1.78rem; }
        .landmark-hero-box { height: 9.8rem; }
        .thumb-3d-float, .spotlight-circle-badge { width: 2.2rem; height: 2.2rem; }
        .country-top-bar { padding: 0.68rem 0.78rem; gap: 0.45rem; }
        .country-pill-chip { padding: 0.3rem 0.58rem; font-size: 0.68rem; gap: 0.28rem; }
        .hscroll #chart_full_heatmap { min-width: 560px; }
        .modal { padding: 0.4rem !important; }
        .modal-dialog { max-width: 97vw !important; min-height: calc(100vh - 0.8rem) !important; min-height: calc(100dvh - 0.8rem) !important; }
        .modal-content { max-height: calc(100vh - 0.8rem) !important; max-height: calc(100dvh - 0.8rem) !important; border-radius: 1rem !important; }
        .modal-header, .modal-body, .modal-footer { padding: 0.68rem 0.8rem !important; }
        .pricing-grid { grid-template-columns: 1fr !important; gap: 0.7rem; }
        .pricing-card { padding: 0.9rem !important; }
      }
      @media (max-width: 550px) {
        .hdr-page-title { font-size: 1.08rem; }
        .hdr-tools { gap: 0.35rem; }
        .hdr-search-pill { flex: 1 1 100%; width: 100%; justify-content: space-between; padding: 0.2rem 0.38rem 0.2rem 0.72rem; }
        .hdr-search-input { flex: 1; min-width: 0; width: 100%; font-size: 0.72rem; }
        .hdr-circle-btn { width: 1.95rem; height: 1.95rem; }
        .kpi-grid { grid-template-columns: repeat(2, minmax(0, 1fr)); gap: 0.52rem; }
        .kpi-tile { padding: 0.62rem 0.64rem; gap: 0.42rem; border-radius: 0.88rem; }
        .kpi-icon { width: 1.85rem; height: 1.85rem; border-radius: 0.58rem; }
        .kpi-num  { font-size: 0.96rem !important; word-break: break-word; }
        .kpi-lbl  { font-size: 0.59rem; line-height: 1.2; }
        .kpi-bg-art { opacity: 0.20; transform: scale(0.65); transform-origin: bottom right; }
        .kat-filter-group { grid-template-columns: 1fr; }
      }
      .sr-only-tts {
        position: fixed; left: -9999px; top: 0; width: 1px; height: 1px;
        overflow: hidden; opacity: 0.01; pointer-events: none;
      }
      .hscroll { overflow-x: auto; width: 100%; -webkit-overflow-scrolling: touch; }
    ")),
    
    tags$script(src = "https://translate.google.com/translate_a/element.js?cb=googleTranslateElementInit"),
    tags$script(HTML("
      function googleTranslateElementInit() {
        if (window.google && google.translate) {
          new google.translate.TranslateElement({ pageLanguage: 'id', autoDisplay: false }, 'google_translate_element');
        }
      }

      window.ahLoadingText = 'Memuat data aksesibilitas...';
      window.ahTtsUnsupported = 'Browser Anda tidak mendukung fitur suara (Text-to-Speech).';

      function ahRegisterShinyHandlers() {
        if (!window.Shiny || !Shiny.addCustomMessageHandler || window._ahHandlersRegistered) return;
        window._ahHandlersRegistered = true;
        Shiny.addCustomMessageHandler('sync_ui_lang', function(msg) {
          if (!msg) return;
          var sq = document.getElementById('global_search_q');
          if (sq && msg.search_ph) sq.setAttribute('placeholder', msg.search_ph);
          var setTitle = function(sel, val) {
            var el = document.querySelector(sel);
            if (el && val) el.setAttribute('title', val);
          };
          setTitle('#btn_global_search', msg.search_title);
          setTitle('.sb-toggle-btn', msg.sb_toggle_title);
          setTitle('#btn_a11y_pop', msg.a11y_title);
          setTitle('#btn_lang_pop', msg.lang_title);
          setTitle('#btn_open_upgrade_modal', msg.pro_title);
          if (msg.loading_txt) window.ahLoadingText = msg.loading_txt;
          if (msg.tts_unsupported) window.ahTtsUnsupported = msg.tts_unsupported;
        });
        Shiny.addCustomMessageHandler('speak_msg', function(msg) { speakText(msg.text, msg.lang, msg.audio || []); });
      }
      ahRegisterShinyHandlers();
      $(document).on('shiny:connected', ahRegisterShinyHandlers);

      window.getActiveTranslateLang = function() {
        var gtCombo = document.querySelector('.goog-te-combo');
        if (gtCombo && gtCombo.value) return gtCombo.value;
        if (document.cookie) {
          var parts = document.cookie.split(';');
          for (var i = 0; i < parts.length; i++) {
            var item = parts[i].trim();
            if (item.indexOf('googtrans=') === 0) {
              var segs = decodeURIComponent(item.slice(10)).split('/');
              if (segs.length >= 3 && segs[2]) return segs[2];
            }
          }
        }
        return 'id';
      };

      var ahGtTimer = null;
      window.nudgeGoogleTranslate = function() {
        var gtCombo = document.querySelector('.goog-te-combo');
        if (!gtCombo || !gtCombo.value || gtCombo.value === 'id') return;
        clearTimeout(ahGtTimer);
        ahGtTimer = setTimeout(function() {
          gtCombo.dispatchEvent(new Event('change'));
        }, 280);
      };

      document.addEventListener('change', function(e) {
        if (e.target && e.target.classList && e.target.classList.contains('goog-te-combo')) {
          var v = (e.target.value || '').toLowerCase();
          if (v === '' || v === 'id') {
            document.cookie = 'googtrans=; expires=Thu, 01 Jan 1970 00:00:00 UTC; path=/;';
            document.cookie = 'googtrans=; expires=Thu, 01 Jan 1970 00:00:00 UTC; domain=' + location.hostname + '; path=/;';
            var frame = document.querySelector('iframe.goog-te-banner-frame');
            if (frame && frame.contentDocument) {
              var restoreBtn = frame.contentDocument.getElementById(':1.restore');
              if (restoreBtn) restoreBtn.click();
            }
            if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('btn_lang_id', Math.random());
          } else if (v === 'en') {
            if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('btn_lang_en', Math.random());
          } else {
            if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('btn_lang_id', Math.random());
          }
          var pop = document.getElementById('lang_popover_box');
          if (pop) pop.classList.remove('show');
        }
      });

      $(document).on('shown.bs.modal', function() { window.nudgeGoogleTranslate(); });
      $(document).on('draw.dt', function() { window.nudgeGoogleTranslate(); });

      $(document).on('shiny:connected', function() {
        ahRegisterShinyHandlers();
        var curTl = (window.getActiveTranslateLang() || 'id').toLowerCase();
        if (curTl === 'en') Shiny.setInputValue('btn_lang_en', Math.random());
        else Shiny.setInputValue('btn_lang_id', Math.random());
      });

      window.requestTranslatedTTS = function(mode) {
        var elId = (mode === 'modal') ? 'tts_modal_script_ui' : 'tts_page_script_ui';
        var el = document.getElementById(elId);
        var txt = el ? (el.innerText || el.textContent || '') : '';
        txt = txt.replace(/\\s+/g, ' ').trim();
        var tl = window.getActiveTranslateLang() || 'id';
        if (window.Shiny && Shiny.setInputValue) {
          Shiny.setInputValue('ah_tts_request', { mode: mode || 'page', text: txt, tl: tl, nonce: Math.random() }, {priority: 'event'});
        }
      };

      window.toggleHeaderPop = function(id, e) {
        if (e) e.stopPropagation();
        ['a11y_popover_box', 'lang_popover_box'].forEach(function(other) {
          if (other !== id) {
            var el = document.getElementById(other);
            if (el) el.classList.remove('show');
          }
        });
        var box = document.getElementById(id);
        if (box) box.classList.toggle('show');
      };

      document.addEventListener('click', function(e) {
        if (!e.target.closest('.hdr-dropdown-wrap')) {
          ['a11y_popover_box', 'lang_popover_box'].forEach(function(id) {
            var el = document.getElementById(id);
            if (el) el.classList.remove('show');
          });
        }
      });

      function toggleDarkMode() {
        document.body.classList.toggle('dark-mode');
        Shiny.setInputValue('is_dark_mode', document.body.classList.contains('dark-mode'), {priority: 'event'});
      }

      function toggleHighContrast() {
        document.body.classList.toggle('high-contrast');
        Shiny.setInputValue('is_high_contrast', document.body.classList.contains('high-contrast'), {priority: 'event'});
      }

      var currentFontPct = 100;
      function adjustFontSize(delta) {
        if (delta === 0) currentFontPct = 100;
        else currentFontPct = Math.max(85, Math.min(125, currentFontPct + delta));
        document.documentElement.style.fontSize = currentFontPct + '%';
      }

      var cachedVoices = [];
      if ('speechSynthesis' in window) {
        cachedVoices = window.speechSynthesis.getVoices();
        window.speechSynthesis.onvoiceschanged = function() { cachedVoices = window.speechSynthesis.getVoices(); };
      }

      function pickNaturalVoice(langCode) {
        if (!cachedVoices || cachedVoices.length === 0) cachedVoices = window.speechSynthesis.getVoices();
        var base = (langCode || 'id').toLowerCase().split('-')[0];
        var candidates = cachedVoices.filter(function(v) {
          var l = (v.lang || '').toLowerCase();
          if (base === 'id') return l.startsWith('id') || l.startsWith('in');
          return l.startsWith(base);
        });
        if (candidates.length === 0) return null;
        var ranked = ['gadis', 'ardi', 'aria', 'jenny', 'nanami', 'keita', 'sunhi', 'samantha', 'natural', 'google', 'online'];
        for (var i = 0; i < ranked.length; i++) {
          var hit = candidates.find(function(v) { return v.name.toLowerCase().includes(ranked[i]); });
          if (hit) return hit;
        }
        return candidates[0];
      }

      var currentAudio = null;
      var audioQueue = [];
      var speechQueue = [];
      var speechActive = false;

      function playNextAudio(fallbackText, langCode) {
        if (!speechActive) return;
        if (!audioQueue.length) {
          speechActive = false;
          Shiny.setInputValue('tts_playing_state', false);
          return;
        }
        var src = audioQueue.shift();
        try {
          currentAudio = new Audio(src);
          currentAudio.playbackRate = 1.0;
          currentAudio.onended = function() {
            if (!speechActive) return;
            setTimeout(function() { playNextAudio(fallbackText, langCode); }, 95);
          };
          currentAudio.onerror = function() {
            currentAudio = null;
            audioQueue = [];
            speakFallbackWebSpeech(fallbackText, langCode);
          };
          var p = currentAudio.play();
          if (p && p.catch) {
            p.catch(function() {
              currentAudio = null;
              audioQueue = [];
              speakFallbackWebSpeech(fallbackText, langCode);
            });
          }
        } catch (err) {
          audioQueue = [];
          speakFallbackWebSpeech(fallbackText, langCode);
        }
      }

      function speakNextChunk(langCode, bestVoice) {
        if (!speechQueue.length) {
          speechActive = false;
          Shiny.setInputValue('tts_playing_state', false);
          return;
        }
        var chunk = speechQueue.shift().trim();
        if (!chunk) { speakNextChunk(langCode, bestVoice); return; }
        var utter = new SpeechSynthesisUtterance(chunk);
        utter.lang = langCode || 'id-ID';
        if (bestVoice) utter.voice = bestVoice;
        utter.rate = 0.88;
        utter.pitch = 1.0;
        utter.onend = function() {
          if (!speechActive) return;
          setTimeout(function() { speakNextChunk(langCode, bestVoice); }, 140);
        };
        utter.onerror = function() {
          speechActive = false;
          Shiny.setInputValue('tts_playing_state', false);
        };
        window.speechSynthesis.speak(utter);
      }

      function speakFallbackWebSpeech(text, langCode) {
        if (!('speechSynthesis' in window)) {
          speechActive = false;
          Shiny.setInputValue('tts_playing_state', false);
          alert(window.ahTtsUnsupported || 'Browser Anda tidak mendukung fitur suara (Text-to-Speech).');
          return;
        }
        window.speechSynthesis.cancel();
        var lang = langCode || 'id-ID';
        var bestVoice = pickNaturalVoice(lang);
        var parts = (text || '').match(/[^.!?\\u3002\\uFF01\\uFF1F\\u061F]+[.!?\\u3002\\uFF01\\uFF1F\\u061F]*/g) || [text];
        speechQueue = parts.filter(function(s) { return s && s.trim().length > 0; });
        speechActive = true;
        Shiny.setInputValue('tts_playing_state', true);
        speakNextChunk(lang, bestVoice);
      }

      function speakText(text, langCode, audioList) {
        stopSpeech();
        speechActive = true;
        Shiny.setInputValue('tts_playing_state', true);
        if (Array.isArray(audioList) && audioList.length > 0) {
          audioQueue = audioList.slice();
          playNextAudio(text, langCode);
        } else {
          speakFallbackWebSpeech(text, langCode);
        }
      }

      function stopSpeech() {
        speechQueue = [];
        audioQueue = [];
        speechActive = false;
        if (currentAudio) {
          try { currentAudio.pause(); currentAudio.currentTime = 0; } catch(e) {}
          currentAudio = null;
        }
        if ('speechSynthesis' in window) {
          window.speechSynthesis.cancel();
        }
        if (window.Shiny && Shiny.setInputValue) Shiny.setInputValue('tts_playing_state', false);
      }

      var wheelSvgHtml = '<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"24\" height=\"24\" viewBox=\"0 0 24 24\" fill=\"none\" stroke=\"#2B4C7E\" stroke-width=\"2.2\" stroke-linecap=\"round\" stroke-linejoin=\"round\"><circle cx=\"12\" cy=\"5.2\" r=\"1.8\" fill=\"#2B4C7E\" stroke=\"none\"/><path d=\"M11 8.8h4M11 8.8l-.6 4.4h4.7l1.5 3.8\"/><path d=\"M8.8 11.2a3.9 3.9 0 1 0 5.3 4.9\" stroke=\"#F59E0B\"/></svg>';

      window.triggerCardBoxLoaders = function(containers, durationMs) {
        var ms = durationMs || 180;
        containers.forEach(function(box) {
          if (!box) return;
          if (getComputedStyle(box).position === 'static') box.style.position = 'relative';
          var old = box.querySelector(':scope > .ah-box-loader');
          if (old) {
            if (old._ahTimer) clearTimeout(old._ahTimer);
            old.remove();
          }
          var isTall = box.offsetHeight > 520;
          var ov = document.createElement('div');
          ov.className = 'ah-box-loader' + (isTall ? ' tall-box' : '');
          ov.innerHTML = '<div class=\"ah-box-stage\"><div class=\"ah-box-ring\"></div><div class=\"ah-box-icon\">' + wheelSvgHtml + '</div></div><div class=\"ah-box-lbl\">' + (window.ahLoadingText || 'Memuat data aksesibilitas...') + '</div>';
          box.appendChild(ov);
          ov._ahTimer = setTimeout(function() {
            ov.classList.add('fade-out');
            setTimeout(function() { if (ov.parentNode) ov.remove(); }, 130);
          }, ms);
        });
      };

      window.triggerDynamicViewLoaders = function(durationMs) {
        var cards = Array.from(document.querySelectorAll('#dynamic_view .featured-card, #dynamic_view .split > .shiny-spinner-output-container, #dynamic_view .ah-kat-stage'))
          .filter(function(el) {
            return el.querySelector('.plotly, .dataTables_wrapper, .catalog-grid, .shiny-spinner-output-container, #landmark_showcase_card, #katalog_grid_ui, #b2b_gap_diagnosis, #sim_revenue_box, #sim_policy_box')
              || el.classList.contains('ah-kat-stage');
          });
        window.triggerCardBoxLoaders(cards, durationMs || 180);
      };

      var lastTabRenderAt = 0;
      $(document).on('shiny:value', function(e) {
        if (!e || !e.target) return;
        var tid = e.target.id;
        if (tid === 'dynamic_view') {
          lastTabRenderAt = Date.now();
          setTimeout(function() { window.triggerDynamicViewLoaders(180); }, 15);
          nudgeGoogleTranslate();
          return;
        }
        if (tid === 'modal_bukti_dt' || tid === 'pro_modal_body_ui' || tid === 'b2b_gap_diagnosis' || tid === 'b2c_req_queue_ui') {
          nudgeGoogleTranslate();
        }
        if (tid === 'modal_bukti_dt') {
          var mb = document.querySelector('.modal-body');
          if (mb) window.triggerCardBoxLoaders([mb], 180);
          return;
        }
        if (Date.now() - lastTabRenderAt < 800) return;

        if (tid === 'landmark_showcase_card') {
          nudgeGoogleTranslate();
        } else if (tid === 'katalog_grid_ui') {
          nudgeGoogleTranslate();
          var ks = document.querySelector('#dynamic_view .ah-kat-stage');
          if (ks) window.triggerCardBoxLoaders([ks], 160);
        } else if (['chart_full_heatmap', 'chart_bar_indikator_all', 'chart_scatter_reg', 'tabel_reg_coef'].indexOf(tid) !== -1) {
          var el = document.getElementById(tid);
          var c = el ? el.closest('.featured-card') : null;
          if (c) window.triggerCardBoxLoaders([c], 160);
        }
      });

      $(document).on('keydown', '#global_search_q', function(e) {
        if (e.key === 'Enter') { e.preventDefault(); $('#btn_global_search').click(); }
      });

      window.jumpCountry = function(neg) {
        if (!neg) return;
        Shiny.setInputValue('quick_country', neg, {priority: 'event'});
        Shiny.setInputValue('nav_menu', 'overview');
        window.scrollTo({top: 260, behavior: 'smooth'});
      };

      window._mapScale = 1.85;
      window.zoomWorldMap = function(factor) {
        var el = document.getElementById('chart_world_map');
        if (!el || !window.Plotly) return;
        var cur = (el.layout && el.layout.geo && el.layout.geo.projection && el.layout.geo.projection.scale)
          ? el.layout.geo.projection.scale : window._mapScale;
        window._mapScale = Math.max(1.0, Math.min(6.0, cur * factor));
        Plotly.relayout(el, {'geo.projection.scale': window._mapScale});
      };

      window.toggleSidebar = function() {
        var f = document.getElementById('ah_app_frame');
        if (!f) return;
        if (window.innerWidth <= 820) {
          f.classList.toggle('sb-mobile-open');
        } else {
          f.classList.toggle('sb-collapsed');
          setTimeout(function() { window.dispatchEvent(new Event('resize')); }, 260);
        }
      };

      document.addEventListener('click', function(e) {
        var f = document.getElementById('ah_app_frame');
        if (!f || !f.classList.contains('sb-mobile-open')) return;
        if (e.target.closest('.sb-nav-btn') || (!e.target.closest('.ah-sidebar') && !e.target.closest('.sb-toggle-btn'))) {
          f.classList.remove('sb-mobile-open');
        }
      });

      window.resetWorldMap = function() {
        var el = document.getElementById('chart_world_map');
        if (!el || !window.Plotly) return;
        window._mapScale = 1.85;
        Plotly.relayout(el, {'geo.projection.scale': 1.85, 'geo.center.lon': 68, 'geo.center.lat': 26});
      };
    "))
  ),
  
  tags$div(class = "app-frame", id = "ah_app_frame",
           
           # ── 1. SIDEBAR NAVIGASI KIRI (VERSI 2 PERBANDINGAN) ─────────────────
           tags$aside(class = "ah-sidebar",
                      tags$div(
                        tags$div(class = "sb-top-brand",
                                 tags$div(class = "hdr-brand",
                                          tags$div(class = "hdr-logo-btn", svg_icon("access_horizon_logo", 28, "currentColor")),
                                          tags$div(class = "sb-brand-txt",
                                                   tags$div(class = "brand-title notranslate", translate = "no", "Access Horizon"),
                                                   tags$div(class = "brand-sub", uiOutput("txt_app_sub", inline = TRUE))
                                          )
                                 ),
                                 tags$button(class = "sb-toggle-btn", onclick = "toggleSidebar()", title = "Perkecil / Perbesar Sidebar", "\u2630")
                        ),
                        tags$div(style = "margin-top:0.4rem;", uiOutput("hdr_nav_pills_ui"))
                      ),
                      tags$button(class = "sb-rail-pro-btn", onclick = "Shiny.setInputValue('btn_open_upgrade_modal', Math.random(), {priority:'event'})", title = "Fitur Pro & Layanan", svg_icon("crown", 16, "#1E293B")),
                      tags$div(class = "sb-bottom-stack",
                               uiOutput("sb_pro_card_ui"),
                               tags$div(class = "sb-copyright-wrap",
                                        tags$div(class = "sb-copyright-txt", "\u00A9 2026 Access Horizon \u00B7 Global Tourism Accessibility Information."),
                                        HTML(panoramic_skyline_svg("sidebar"))
                               )
                      )
           ),
           
           # ── 2. AREA KONTEN KANAN (COMPACT HEADER + WORKSPACE) ──────────────
           tags$div(class = "ah-main-pane",
                    tags$header(class = "top-hero-header",
                                tags$div(class = "hdr-skyline-clip", HTML(panoramic_skyline_svg("header"))),
                                tags$div(class = "hdr-top-row",
                                         uiOutput("hdr_title_ui"),
                                         tags$div(class = "hdr-tools",
                                                  tags$div(class = "hdr-search-pill",
                                                           tags$input(id = "global_search_q", type = "text", class = "hdr-search-input",
                                                                      placeholder = "Search destinasi / negara...",
                                                                      oninput = "Shiny.setInputValue('global_search_q', this.value)"),
                                                           actionButton("btn_global_search", svg_icon("search", 15, "currentColor"),
                                                                        style = "background:transparent; border:none; color:inherit; padding:0.15rem; cursor:pointer;", title = "Cari")
                                                  ),
                                                  uiOutput("tts_circle_ui", inline = TRUE),
                                                  tags$div(class = "hdr-dropdown-wrap",
                                                           tags$button(id = "btn_a11y_pop", class = "hdr-circle-btn", onclick = "toggleHeaderPop('a11y_popover_box', event)", title = "Aksesibilitas Disabilitas",
                                                                       svg_icon("eye", 17)),
                                                           tags$div(class = "hdr-popover", id = "a11y_popover_box",
                                                                    tags$div(style = "font-size:0.7rem; font-weight:800; color:var(--text-muted); margin-bottom:0.4rem;", uiOutput("a11y_hdr_lbl", inline = TRUE)),
                                                                    tags$div(style = "display:flex; gap:0.35rem; margin-bottom:0.45rem;",
                                                                             tags$button(class = "btn-open-detail notranslate", style = "margin:0;", translate = "no", onclick = "adjustFontSize(-8)", "A-"),
                                                                             tags$button(class = "btn-open-detail notranslate", style = "margin:0;", translate = "no", onclick = "adjustFontSize(0)", "A"),
                                                                             tags$button(class = "btn-open-detail notranslate", style = "margin:0;", translate = "no", onclick = "adjustFontSize(8)", "A+")
                                                                    ),
                                                                    uiOutput("a11y_tools_ui")
                                                           )
                                                  ),
                                                  tags$div(class = "hdr-dropdown-wrap",
                                                           tags$button(id = "btn_lang_pop", class = "hdr-circle-btn", onclick = "toggleHeaderPop('lang_popover_box', event)", title = "Bahasa / Language",
                                                                       svg_icon("globe", 17)),
                                                           tags$div(class = "hdr-popover", id = "lang_popover_box",
                                                                    tags$div(style = "font-size:0.7rem; font-weight:800; color:var(--text-muted); margin-bottom:0.35rem;", "PILIH BAHASA / TRANSLATE"),
                                                                    tags$div(id = "google_translate_element")
                                                           )
                                                  ),
                                                  uiOutput("theme_circle_ui", inline = TRUE),
                                                  actionButton("btn_open_upgrade_modal", svg_icon("crown", 16), class = "hdr-circle-btn active-btn", title = "Fitur Pro & Layanan")
                                         )
                                )
                    ),
                    
                    tags$main(uiOutput("dynamic_view")),
                    tags$div(class = "sr-only-tts", uiOutput("tts_page_script_ui"), uiOutput("tts_modal_script_ui")),
                    tags$div(class = "mobile-foot-bar", "\u00A9 2026 Access Horizon \u00B7 Global Tourism Accessibility Information.")
           )
  )
)

# ==============================================================================
# 5. SERVER LOGIC
# ==============================================================================

server <- function(input, output, session) {
  
  current_menu     <- reactiveVal("overview")
  active_country   <- reactiveVal("Prancis")
  katalog_init_neg <- reactiveVal("all")
  katalog_override <- reactiveVal(FALSE)
  lang             <- reactiveVal("id")
  dark_mode        <- reactiveVal(FALSE)
  cb_mode          <- reactiveVal(FALSE)
  hc_mode          <- reactiveVal(FALSE)
  tts_playing      <- reactiveVal(FALSE)
  
  t <- function(key) i18n[[lang()]][[key]]
  tr <- function(id_txt, en_txt) if (identical(lang(), "id")) id_txt else en_txt
  tr_negara <- function(x) {
    if (identical(lang(), "id")) return(x)
    out <- unname(tr_negara_map[as.character(x)])
    ifelse(is.na(out), as.character(x), out)
  }
  tr_kawasan <- function(x) if (identical(lang(), "id")) as.character(x) else ifelse(as.character(x) == "Eropa", "Europe", as.character(x))
  tr_kat <- function(x) {
    if (identical(lang(), "id")) return(x)
    out <- unname(tr_kat_map[as.character(x)])
    ifelse(is.na(out), as.character(x), out)
  }

  observeEvent(lang(), {
    is_id <- identical(lang(), "id")
    session$sendCustomMessage("sync_ui_lang", list(
      search_ph       = if (is_id) "Search destinasi / negara..." else "Search destinations / countries...",
      search_title    = if (is_id) "Cari" else "Search",
      sb_toggle_title = if (is_id) "Perkecil / Perbesar Sidebar" else "Collapse / Expand Sidebar",
      a11y_title      = if (is_id) "Aksesibilitas Disabilitas" else "Accessibility Tools",
      lang_title      = "Bahasa / Language",
      pro_title       = if (is_id) "Fitur Pro & Layanan" else "Pro Features & Services",
      loading_txt     = if (is_id) "Memuat data aksesibilitas..." else "Loading accessibility data...",
      tts_unsupported = if (is_id) "Browser Anda tidak mendukung fitur suara (Text-to-Speech)." else "Your browser does not support Text-to-Speech."
    ))
  }, ignoreInit = TRUE)
  
  observeEvent(input$nav_menu, {
    if (input$nav_menu %in% c("overview", "desc", "heatmap", "regresi", "katalog", "metode", "bisnis")) {
      if (input$nav_menu == "katalog") {
        katalog_init_neg("all")
        katalog_override(TRUE)
        updateSelectInput(session, "filter_kat_reg", selected = "all")
        updateSelectInput(session, "filter_kat_neg", selected = "all")
      }
      current_menu(input$nav_menu)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$open_country_katalog, {
    neg <- input$open_country_katalog
    if (!is.null(neg) && neg %in% negara_list) {
      katalog_init_neg(neg)
      katalog_override(TRUE)
      updateSelectInput(session, "filter_kat_reg", selected = "all")
      updateSelectInput(session, "filter_kat_neg", selected = neg)
      current_menu("katalog")
    }
  })

  observeEvent(input$filter_kat_neg, {
    if (isTRUE(katalog_override()) && identical(input$filter_kat_neg, katalog_init_neg())) {
      katalog_override(FALSE)
    } else if (!isTRUE(katalog_override())) {
      katalog_init_neg(input$filter_kat_neg)
    }
  }, ignoreInit = TRUE)

  observeEvent(input$filter_kat_reg, {
    if (isTRUE(katalog_override()) && identical(input$filter_kat_reg, "all")) {
      # keep negara override intact
    } else if (!identical(input$filter_kat_reg, "all")) {
      katalog_override(FALSE)
    }
  }, ignoreInit = TRUE)
  
  observeEvent(input$btn_lang_id, { lang("id") })
  observeEvent(input$btn_lang_en, { lang("en") })
  observeEvent(input$is_dark_mode, { dark_mode(isTRUE(input$is_dark_mode)) })
  observeEvent(input$is_high_contrast, { hc_mode(isTRUE(input$is_high_contrast)) })
  observeEvent(input$btn_cb_toggle, { cb_mode(!cb_mode()) })
  observeEvent(input$quick_country, { active_country(input$quick_country) })
  observeEvent(input$tts_playing_state, { tts_playing(isTRUE(input$tts_playing_state)) })
  
  observeEvent(event_data("plotly_click", source = "world_map_src"), {
    ed <- event_data("plotly_click", source = "world_map_src")
    if (!is.null(ed) && !is.null(ed$key)) {
      clicked_neg <- as.character(ed$key[1])
      if (clicked_neg %in% negara_list) active_country(clicked_neg)
    }
  })
  
  pal_colors <- reactive({
    if (cb_mode()) {
      list(good = "#0072B2", bad = "#D55E00", eropa = "#0072B2", asia = "#E69F00", accent = "#56B4E9")
    } else {
      list(good = "#2B4C7E", bad = "#C8523B", eropa = "#2B4C7E", asia = "#D98A26", accent = "#1E7866")
    }
  })
  
  plotly_theme <- function(p) {
    is_dk <- dark_mode() || hc_mode()
    fc <- if (is_dk) "#E2E8F0" else "#1E293B"
    gc <- if (is_dk) "rgba(148,163,184,0.16)" else "rgba(15,23,42,0.08)"
    p %>%
      layout(
        paper_bgcolor = "rgba(0,0,0,0)", plot_bgcolor = "rgba(0,0,0,0)",
        font = list(family = "DM Sans, sans-serif", color = fc),
        xaxis = list(gridcolor = gc), yaxis = list(gridcolor = gc)
      ) %>% config(displayModeBar = FALSE, responsive = TRUE)
  }
  
  output$txt_app_sub <- renderUI({ t("app_sub") })
  output$a11y_hdr_lbl <- renderUI({ tr("AKSESIBILITAS LAYAR", "DISPLAY ACCESSIBILITY") })

  output$sb_pro_card_ui <- renderUI({
    tags$div(class = "sb-footer-card",
             tags$div(class = "sb-pro-head",
                      tags$div(style = "display:flex; align-items:center; gap:0.45rem; min-width:0;",
                               tags$div(class = "sb-pro-icon-box", svg_icon("crown", 13, "#1E293B")),
                               tags$div(
                                 tags$div(style = "font-weight:800; font-size:0.74rem; color:#FFFFFF; line-height:1.1;", tr("Fitur Pro", "Pro Features")),
                                 tags$div(style = "font-size:0.57rem; color:rgba(255,255,255,0.72);", tr("Wisatawan & Pengelola", "Travelers & Managers"))
                               )
                      ),
                      tags$span(class = "sb-pro-pill", "PRO")
             ),
             tags$div(class = "sb-pro-feats",
                      tags$div(class = "sb-pro-feat-row", svg_icon("check", 11, "#34D399"), tags$span(tr("Request Audit 2\u00D724 Jam", "2\u00D724 Hr Audit Request"))),
                      tags$div(class = "sb-pro-feat-row", svg_icon("check", 11, "#34D399"), tags$span(tr("Laporan Gap & Spotlight", "Gap Report & Spotlight")))
             ),
             tags$button(class = "sb-pro-cta",
                         onclick = "Shiny.setInputValue('btn_open_upgrade_modal', Math.random(), {priority:'event'})",
                         tags$span(style = "display:inline-flex; align-items:center; gap:0.32rem;", svg_icon("sparkles", 12, "#D97706"), tr("Jelajahi Paket", "Explore Plans")),
                         tags$span("\u2192"))
    )
  })
  
  # HEADER TITLE & NAV PILLS
  output$hdr_title_ui <- renderUI({
    info <- switch(current_menu(),
                   overview = t("page_overview"), desc = t("page_desc"), heatmap = t("page_heatmap"),
                   regresi = t("page_regresi"), katalog = t("page_katalog"), metode = t("page_metode"),
                   bisnis = t("page_bisnis")
    )
    tags$div(
      tags$div(class = "hdr-page-title", info[1]),
      tags$div(class = "hdr-page-sub", info[2])
    )
  })
  
  output$hdr_nav_pills_ui <- renderUI({
    cur <- current_menu()
    mk_sb <- function(id, ic, lbl) {
      tags$button(
        class = paste("sb-nav-btn", if (cur == id) "active" else ""),
        onclick = sprintf("Shiny.setInputValue('nav_menu', '%s', {priority:'event'})", id),
        title = lbl,
        svg_icon(ic, 17, "currentColor"),
        tags$span(class = "sb-nav-lbl", lbl)
      )
    }
    tags$div(class = "sb-nav-list",
             mk_sb("overview", "compass",  t("nav_overview")),
             mk_sb("desc",     "trend_up", t("nav_desc")),
             mk_sb("heatmap",  "sliders",  t("nav_heatmap")),
             mk_sb("regresi",  "target",   t("nav_regresi")),
             mk_sb("katalog",  "search",   t("nav_katalog")),
             mk_sb("metode",   "book",     t("nav_metode")),
             mk_sb("bisnis",   "sparkles", t("nav_bisnis"))
    )
  })
  
  # HEADER UTILITY CONTROLS
  output$tts_circle_ui <- renderUI({
    if (tts_playing()) {
      tags$button(class = "hdr-circle-btn active-btn", onclick = "stopSpeech()", title = t("stop_tts_btn"), svg_icon("stop_circle", 17))
    } else {
      tags$button(id = "btn_tts_page", class = "hdr-circle-btn", onclick = "requestTranslatedTTS('page')", title = t("tts_btn"), svg_icon("speaker", 17))
    }
  })
  
  output$a11y_tools_ui <- renderUI({
    tags$div(style = "display:flex; flex-direction:column; gap:0.35rem;",
             tags$button(class = "btn-open-detail", style = "margin:0;", onclick = "toggleHighContrast()", svg_icon("eye", 14), t("contrast_btn")),
             actionButton("btn_cb_toggle", tagList(svg_icon("palette", 14), t("cb_btn")), class = "btn-open-detail", style = "margin:0;")
    )
  })
  
  output$theme_circle_ui <- renderUI({
    tags$button(
      class = paste("hdr-circle-btn", if (dark_mode()) "active-btn" else ""),
      onclick = "toggleDarkMode()",
      title = if (dark_mode()) tr("Mode Terang", "Light Mode") else tr("Mode Gelap", "Dark Mode"),
      if (dark_mode()) svg_icon("sun", 17) else svg_icon("moon", 17)
    )
  })
  
  # SERVER MULTI-LANGUAGE NATURAL VOICE HELPER (Google Neural MP3 + Clean Fallback)
  build_tts_audio_chunks <- function(text, tl = "id") {
    tryCatch({
      text <- enc2utf8(as.character(text %||% ""))
      if (!nzchar(trimws(text))) return(list())
      max_len <- if (grepl("[^\\x01-\\x7F]", text, perl = TRUE)) 75L else 160L
      sent_pat <- enc2utf8("(?<=[.!?\u3002\uFF01\uFF1F\u061F])\\s*")
      comma_pat <- enc2utf8("(?<=[,\u3001\uFF0C\u060C])\\s*")
      sents <- unlist(strsplit(text, sent_pat, perl = TRUE))
      clauses <- character(0)
      for (s in sents) {
        s <- trimws(s)
        if (!nzchar(s)) next
        if (nchar(s) <= max_len) {
          clauses <- c(clauses, s)
        } else {
          sub_p <- trimws(unlist(strsplit(s, comma_pat, perl = TRUE)))
          buf <- ""
          for (p in sub_p) {
            cand <- if (nzchar(buf)) paste(buf, p) else p
            if (nchar(cand) <= max_len) buf <- cand
            else {
              if (nzchar(buf)) clauses <- c(clauses, buf)
              while (nchar(p) > max_len) {
                clauses <- c(clauses, substr(p, 1, max_len))
                p <- substr(p, max_len + 1, nchar(p))
              }
              buf <- p
            }
          }
          if (nzchar(buf)) clauses <- c(clauses, buf)
        }
      }
      old_to <- getOption("timeout"); options(timeout = 3); on.exit(options(timeout = old_to), add = TRUE)
      out <- list()
      for (cl in clauses) {
        if (!nzchar(trimws(cl))) next
        b64 <- tryCatch({
          tf <- tempfile(fileext = ".mp3"); on.exit(unlink(tf), add = TRUE)
          u <- paste0("https://translate.google.com/translate_tts?ie=UTF-8&client=tw-ob&tl=", URLencode(enc2utf8(tl), reserved = TRUE), "&q=", URLencode(enc2utf8(cl), reserved = TRUE))
          utils::download.file(u, tf, mode = "wb", quiet = TRUE, headers = c("User-Agent" = "Mozilla/5.0"))
          sz <- file.info(tf)$size
          if (!is.na(sz) && sz > 350) paste0("data:audio/mpeg;base64,", jsonlite::base64_enc(readBin(tf, "raw", sz))) else NULL
        }, error = function(e) NULL)
        if (is.null(b64)) return(list())
        out[[length(out) + 1]] <- b64
      }
      out
    }, error = function(e) list())
  }

  # HIDDEN TRANSLATABLE NARRATION SCRIPTS (Auto-translated by Google Translate into ANY language!)
  tts_page_text_r <- reactive({
    cur <- current_menu()
    eropa_r <- data_kawasan$Persen_Rata[data_kawasan$Kawasan == "Eropa"]
    asia_r  <- data_kawasan$Persen_Rata[data_kawasan$Kawasan == "Asia"]
    act_c   <- active_country()
    c_row   <- filter(data_negara, Negara == act_c)
    id_num  <- function(x) gsub("\\.", ",", sprintf("%.1f", as.numeric(x)))

    if (lang() == "id") {
      switch(cur,
        overview = sprintf(
          "Halo, selamat datang di Beranda Access Horizon. Dari 80 destinasi di 8 negara, kepatuhan rata-rata Eropa mencapai %s persen, sedangkan Asia %s persen. Saat ini Anda sedang melihat profil negara %s dengan skor %s persen.",
          id_num(eropa_r), id_num(asia_r), act_c, id_num(c_row$Persen_Total)
        ),
        desc = sprintf(
          "Ini adalah halaman Visualisasi Deskriptif. Prancis berada di peringkat teratas sebesar %s persen, sedangkan Indonesia masih di angka %s persen. Di bagian tengah juga tersedia kurva perbandingan lima dimensi antara Eropa dan Asia.",
          id_num(data_negara$Persen_Total[data_negara$Negara=="Prancis"]),
          id_num(data_negara$Persen_Total[data_negara$Negara=="Indonesia"])
        ),
        heatmap = sprintf(
          "Anda sedang melihat Matriks Ketersediaan Indikator untuk %s. Kotak berwarna biru tua menandakan informasi tersedia di situs resmi, sedangkan warna merah bata berarti belum tersedia.",
          input$filter_hm_negara %||% "Eropa"
        ),
        regresi = {
          r <- reg_engine()
          sprintf(
            "Ini adalah halaman Analisis Regresi Linier pada 79 destinasi valid. Nilai determinasinya mencapai %s persen dengan tingkat signifikansi sangat kuat di bawah 0,001.",
            id_num(r$r2 * 100)
          )
        },
        katalog = "Halaman Katalog ini memuat 80 destinasi wisata lengkap dengan tautan bukti resmi. Silakan filter berdasarkan kawasan atau negara yang ingin Anda periksa.",
        metode = "Halaman Metodologi ini memaparkan judul analisis masalah, latar belakang kesenjangan informasi, protokol penilaian, serta kurva perbandingan skor antar negara.",
        bisnis = "Halaman Peluang Usaha ini memetakan empat solusi bisnis yang lahir langsung dari akar masalah data, mulai dari jasa konten sensorik bahasa isyarat dan braille, kemitraan transportasi aksesibel, optimasi halaman web pengelola, hingga request audit wisatawan."
      )
    } else {
      switch(cur,
        overview = sprintf("Welcome to Access Horizon. Across eighty destinations in eight countries, Europe scores %.1f percent while Asia scores %.1f percent. You are currently viewing %s at %.1f percent.", eropa_r, asia_r, tr_negara(act_c), c_row$Persen_Total),
        desc = "You are viewing Descriptive Analytics, comparing country rankings, the five-dimension radar, and multi-country comparison curves. France leads at 79.3 percent while Indonesia trails at 12.0 percent.",
        heatmap = sprintf("You are viewing the Indicator Availability Matrix for %s.", tr_negara(tr_kawasan(input$filter_hm_negara %||% "Eropa"))),
        regresi = { r <- reg_engine(); sprintf("This is OLS Regression Analysis across 79 valid destinations, yielding an R-squared of %.1f percent.", r$r2 * 100) },
        katalog = "This Destination Catalog lists eighty tourist sites along with verified accessibility evidence links.",
        metode = "This Methodology page outlines the problem statement, background, scoring rules, and country comparison curve.",
        bisnis = "This Business Opportunities page presents four data-driven ventures tackling missing sign language, accessible transport, tactile guides, and web accessibility pages."
      )
    }
  })

  output$tts_page_script_ui <- renderUI({ tags$span(tts_page_text_r()) })

  tts_modal_text_r <- reactive({
    dname <- selected_modal_dest()
    if (is.null(dname)) return("")
    r <- filter(data_utama, Destinasi == dname)[1, ]
    if (lang() == "id") {
      if (r$Is_BT) paste0(r$Destinasi, " di ", r$Kota, ", ", r$Negara, ". Status belum terverifikasi karena situs web resmi tidak dapat diakses.")
      else paste0(r$Destinasi, " di ", r$Kota, ", ", r$Negara, ". Skor keterbukaan aksesibilitas sebesar ", gsub("\\.", ",", sprintf("%.1f", r$Persen)), " persen.")
    } else {
      if (r$Is_BT) paste0(r$Destinasi, " in ", r$Kota, ", ", tr_negara(r$Negara), ". Official website returned restricted access.")
      else paste0(r$Destinasi, " in ", r$Kota, ", ", tr_negara(r$Negara), ". Accessibility score is ", round(r$Persen, 1), " percent.")
    }
  })

  output$tts_modal_script_ui <- renderUI({ tags$span(tts_modal_text_r()) })

  # MULTI-LANGUAGE CONTEXT-AWARE TTS HANDLER (Speaks in Japanese, English, Korean, Arabic, French, etc.)
  observeEvent(input$ah_tts_request, {
    tryCatch({
      req_d <- input$ah_tts_request
      if (is.null(req_d)) return()
      mode  <- req_d$mode %||% "page"
      tl    <- trimws(as.character(req_d$tl %||% if (lang() == "id") "id" else "en"))
      if (!nzchar(tl)) tl <- if (lang() == "id") "id" else "en"
      msg   <- trimws(as.character(req_d$text %||% ""))
      if (!nzchar(msg)) msg <- if (mode == "modal") tts_modal_text_r() else tts_page_text_r()
      if (!nzchar(msg)) return()

      bcp_map <- c(
        id = "id-ID", en = "en-US", ja = "ja-JP", ko = "ko-KR", fr = "fr-FR",
        de = "de-DE", es = "es-ES", it = "it-IT", ar = "ar-SA", ms = "ms-MY",
        th = "th-TH", vi = "vi-VN", ru = "ru-RU", pt = "pt-BR", nl = "nl-NL",
        "zh-CN" = "zh-CN", "zh-TW" = "zh-TW"
      )
      speech_lang <- if (tl %in% names(bcp_map)) unname(bcp_map[tl]) else tl
      aud <- build_tts_audio_chunks(msg, tl = tl)
      session$sendCustomMessage("speak_msg", list(text = msg, lang = speech_lang, audio = aud))
    }, error = function(e) {
      session$sendCustomMessage("speak_msg", list(text = tts_page_text_r(), lang = "id-ID", audio = list()))
    })
  })
  
  # PRO MODAL (2-STEP INTERACTIVE FLOW: Pilih Paket -> Penjelasan & Demo di Dalam Pop-up)
  pro_modal_step <- reactiveVal("list")
  pro_b2c_default <- reactiveVal("Express 2x24 Jam")

  audit_requests_rv <- reactiveVal(
    data.frame(
      Destinasi = c("Taman Mini Indonesia Indah (Jakarta)", "Candi Ratu Boko (Yogyakarta)"),
      Catatan   = c("Cek akses kursi roda & toilet (URL dicari tim)", "Panduan ramp & audio (URL dicari tim)"),
      Tier      = c("Wishlist", "Express"),
      stringsAsFactors = FALSE
    )
  )

  observeEvent(input$btn_submit_audit_req, {
    nm <- trimws(input$req_dest_name %||% "")
    nt <- trimws(input$req_dest_note %||% "")
    tier_v <- input$req_dest_tier %||% "Wishlist Gratis"
    if (!nzchar(nm)) {
      showNotification(tr("Isi nama destinasi wisata terlebih dahulu.", "Please enter a tourist destination name first."), type = "warning")
      return()
    }
    if (!nzchar(nt)) nt <- tr("URL resmi & 15 indikator dicari tim auditor", "Official URL & 15 indicators researched by our team")
    tier_code <- if (tier_v == "Express 2x24 Jam") "Express" else "Wishlist"
    lbl_tr <- if (tier_code == "Express") tr("Express 2x24 Jam", "2x24 Hr Express") else tr("Wishlist Gratis (\u00B13 Minggu)", "Free Wishlist (~3 Weeks)")
    old_df <- audit_requests_rv()
    new_row <- data.frame(Destinasi = nm, Catatan = nt, Tier = tier_code, stringsAsFactors = FALSE)
    audit_requests_rv(rbind(new_row, old_df))
    updateTextInput(session, "req_dest_name", value = "")
    updateTextInput(session, "req_dest_note", value = "")
    showNotification(
      tr(paste0("Request audit untuk '", nm, "' masuk daftar (", lbl_tr, ")! Tim kami akan mencari website resminya."),
         paste0("Audit request for '", nm, "' added (", lbl_tr, ")! Our team will locate its official website.")),
      type = "message"
    )
  })

  output$pro_modal_title_ui <- renderUI({
    st <- pro_modal_step()
    ttl <- if (st == "b2c") tr("Request Audit 15 Indikator \u00B7 Layanan Wisatawan", "15-Indicator Audit Request \u00B7 Travelers")
    else if (st == "b2b") tr("Paket Optimasi & Sponsored Spotlight \u00B7 Pengelola", "Optimization & Sponsored Spotlight \u00B7 Managers")
    else tr("Fitur Pro & Layanan Access Horizon", "Access Horizon Pro Features & Services")
    tags$div(style = "font-weight:800; font-size:1.15rem; display:flex; align-items:center; gap:0.5rem;", svg_icon("crown", 20, "#F59E0B"), ttl)
  })

  output$b2c_req_queue_ui <- renderUI({
    df <- head(audit_requests_rv(), 4)
    tags$div(class = "inner-soft-box", style = "padding:0.65rem 0.85rem;",
             tags$div(style = "font-size:0.72rem; font-weight:800; color:var(--text-muted); margin-bottom:0.4rem;",
                      tr("ANTREAN AUDIT DESTINASI TERBARU:", "LATEST DESTINATION AUDIT QUEUE:")),
             lapply(seq_len(nrow(df)), function(i) {
               is_exp <- identical(df$Tier[i], "Express")
               badge_bg <- if (is_exp) "#FEF3C7" else "#E0F2FE"
               badge_tx <- if (is_exp) "#92400E" else "#0369A1"
               badge_lbl <- if (is_exp) tr("Express 2x24 Jam", "2x24 Hr Express") else tr("Wishlist Gratis (\u00B13 Minggu)", "Free Wishlist (~3 Weeks)")
               tags$div(style = "display:flex; justify-content:space-between; align-items:center; gap:0.5rem; padding:0.35rem 0; border-bottom:1px solid var(--border-subtle); font-size:0.77rem;",
                        tags$div(tags$strong(df$Destinasi[i]), tags$div(style = "font-size:0.69rem; color:var(--text-muted);", df$Catatan[i])),
                        tags$span(style = sprintf("background:%s; color:%s; padding:0.15rem 0.5rem; border-radius:99px; font-size:0.68rem; font-weight:800; white-space:nowrap;", badge_bg, badge_tx), badge_lbl)
               )
             })
    )
  })

  output$b2b_gap_diagnosis <- renderUI({
    dname <- input$b2b_low_dest
    if (is.null(dname) || !(dname %in% data_valid$Destinasi)) return(NULL)
    r <- filter(data_valid, Destinasi == dname)[1, ]
    cur_pct <- round(r$Persen, 1)
    dig_missing <- 4 - r$Skor_Informasi
    other_missing <- (15 - r$Total_1) - dig_missing
    proj_after_web <- round((r$Total_1 + dig_missing) / 15 * 100, 1)
    passes_spotlight <- proj_after_web >= 60

    tags$div(class = "inner-soft-box", style = "padding:0.85rem 0.95rem; display:flex; flex-direction:column; gap:0.55rem;",
             tags$div(style = "display:flex; justify-content:space-between; align-items:center;",
                      tags$div(tags$div(style = "font-size:0.7rem; font-weight:700; color:var(--text-muted);", tr("SKOR SAAT INI", "CURRENT SCORE")),
                               tags$div(style = "font-size:1.45rem; font-weight:800; color:#C8523B;", paste0(cur_pct, "%"))),
                      tags$div(style = "text-align:center; font-size:0.74rem; color:var(--text-muted);",
                               tags$div(tr("Gap Website (I1-I4): ", "Website Gap (I1-I4): "), tags$strong(paste0(dig_missing, " / 4"))),
                               tags$div(tr("Gap Fasilitas Lain: ", "Other Facility Gap: "), tags$strong(paste0(other_missing, " / 11")))),
                      tags$div(style = "text-align:right;",
                               tags$div(style = "font-size:0.7rem; font-weight:700; color:var(--text-muted);", tr("SETELAH OPTIMASI WEB", "AFTER WEB OPTIMIZATION")),
                               tags$div(style = sprintf("font-size:1.45rem; font-weight:800; color:%s;", if (passes_spotlight) "#0D9488" else "#D97706"),
                                        paste0(proj_after_web, "%")))
             ),
             tags$div(style = "font-size:0.76rem; padding-top:0.45rem; border-top:1px solid var(--border-subtle); color:var(--text-muted);",
                      tags$strong(tr("Status Sponsored Spotlight: ", "Sponsored Spotlight Status: ")),
                      if (passes_spotlight) {
                        tags$span(style = "color:#0D9488; font-weight:800;", tr("LOLOS (\u2265 60%) setelah lengkapi Halaman Accessibility!", "ELIGIBLE (\u2265 60%) once Accessibility Page is completed!"))
                      } else {
                        need_n <- max(1, ceiling(0.6 * 15) - (r$Total_1 + dig_missing))
                        tags$span(style = "color:#D97706; font-weight:800;", tr(paste0("Perlu tambah ", need_n, " fasilitas lain untuk tembus \u2265 60%."),
                                                                                paste0("Needs ", need_n, " more indicator(s) to reach \u2265 60%.")))
                      })
    )
  })

  output$pro_modal_body_ui <- renderUI({
    st <- pro_modal_step()
    if (st == "list") {
      tagList(
        tags$p(style = "font-size:0.88rem; opacity:0.88; margin-bottom:1rem;",
               tr("Pilih layanan di bawah untuk melihat rincian fitur serta menggunakannya secara langsung:",
                  "Select a service below to explore its details or use it directly:")),
        tags$div(class = "pricing-grid",
                 tags$div(class = "pricing-card",
                          tags$div(
                            tags$span(style = "background:#E0F2FE; color:#0369A1; font-size:0.66rem; font-weight:800; padding:0.18rem 0.55rem; border-radius:99px;", tr("WISATAWAN", "TRAVELERS")),
                            tags$div(style = "font-weight:800; color:#1E293B; font-size:1.05rem; margin-top:0.45rem;", tr("Wishlist Audit Gratis", "Free Wishlist Audit")),
                            tags$div(style = "font-size:1.55rem; font-weight:800; margin:0.35rem 0;", "Rp 0", tags$span(style = "font-size:0.74rem; font-weight:600; color:var(--text-muted);", tr(" \u00B7 Antrean 3 Minggu", " \u00B7 3-Week Queue"))),
                            tags$ul(style = "font-size:0.79rem; padding-left:1.1rem; line-height:1.75;",
                                    tags$li(tr("Eksplorasi 80+ Destinasi & Bukti Resmi", "Explore 80+ Destinations & Official Proof")),
                                    tags$li(tags$strong(tr("Usulkan Destinasi Baru (Estimasi 3 Minggu)", "Suggest New Destinations (~3-Week Queue)"))),
                                    tags$li(tr("Cukup Isi Nama Tempat \u2014 URL Kami yang Cari", "Just Enter Place Name \u2014 We Find the URL"))
                            )
                          ),
                          actionButton("btn_pick_wishlist", tr("Pelajari & Ajukan Wishlist \u2192", "Learn & Submit Wishlist \u2192"), class = "btn-open-detail")
                 ),
                 tags$div(class = "pricing-card featured-pro",
                          tags$div(
                            tags$div(style = "display:flex; justify-content:space-between; align-items:center;",
                                     tags$span(style = "background:#CCFBF1; color:#0F766E; font-size:0.66rem; font-weight:800; padding:0.18rem 0.55rem; border-radius:99px;", tr("WISATAWAN", "TRAVELERS")),
                                     tags$span(style = "background:#F59E0B; color:#1E293B; font-size:0.64rem; font-weight:800; padding:0.16rem 0.5rem; border-radius:99px;", tr("POPULER", "POPULAR"))),
                            tags$div(style = "font-weight:800; color:#0F766E; font-size:1.05rem; margin-top:0.45rem;", tr("Express Audit 2\u00D724 Jam", "2\u00D724 Hr Express Audit")),
                            tags$div(style = "font-size:1.55rem; font-weight:800; margin:0.35rem 0;", "Rp 75 Rb", tags$span(style = "font-size:0.75rem; font-weight:500;", tr("/destinasi", "/destination"))),
                            tags$ul(style = "font-size:0.79rem; padding-left:1.1rem; line-height:1.75;",
                                    tags$li(tags$strong(tr("Audit 15 Indikator Selesai dalam 2\u00D724 Jam", "15-Indicator Audit Completed in 48 Hours"))),
                                    tags$li(tr("Tim Auditor Mencari & Memverifikasi Web Resmi", "Auditor Team Finds & Verifies Official Site")),
                                    tags$li(tr("Ringkasan Akses Lengkap Sebelum Berangkat", "Full Pre-Visit Accessibility Summary"))
                            )
                          ),
                          actionButton("btn_pick_express", tr("Lihat Detail & Ajukan Audit \u2192", "View Details & Request Audit \u2192"), class = "btn-upgrade-cta")
                 ),
                 tags$div(class = "pricing-card",
                          tags$div(
                            tags$span(style = "background:#DBEAFE; color:#1D4ED8; font-size:0.66rem; font-weight:800; padding:0.18rem 0.55rem; border-radius:99px;", tr("PENGELOLA DESTINASI", "SITE MANAGERS")),
                            tags$div(style = "font-weight:800; color:#1D4ED8; font-size:1.05rem; margin-top:0.45rem;", tr("Optimasi & Spotlight", "Optimization & Spotlight")),
                            tags$div(style = "font-size:1.55rem; font-weight:800; margin:0.35rem 0;", "Rp 500 Rb", tags$span(style = "font-size:0.75rem; font-weight:500;", tr("/paket", "/package"))),
                            tags$ul(style = "font-size:0.79rem; padding-left:1.1rem; line-height:1.75;",
                                    tags$li(tags$strong(tr("Laporan Gap 15 Indikator (Skor < 50%)", "15-Indicator Gap Report (Score < 50%)"))),
                                    tags$li(tags$strong(tr("Panduan Pembuatan Halaman Accessibility", "Accessibility Web Page Playbook"))),
                                    tags$li(tr("Syarat Naik Skor \u2265 60% untuk Sponsored Spotlight", "Reach \u2265 60% Score for Sponsored Spotlight"))
                            )
                          ),
                          actionButton("btn_pick_b2b", tr("Lihat Detail & Cek Gap \u2192", "View Details & Check Gap \u2192"), class = "btn-open-detail")
                 )
        )
      )
    } else if (st == "b2c") {
      tagList(
        tags$div(style = "display:flex; justify-content:space-between; align-items:center; gap:0.5rem; margin-bottom:0.85rem; flex-wrap:wrap;",
                 actionButton("btn_pro_back", tr("\u2190 Kembali ke Daftar Paket", "\u2190 Back to Packages"), class = "btn-open-detail", style = "width:auto; margin:0; padding:0.4rem 0.85rem;"),
                 tags$span(style = "background:#E0F2FE; color:#0369A1; font-size:0.7rem; font-weight:800; padding:0.25rem 0.7rem; border-radius:99px;", tr("LAYANAN WISATAWAN \u00B7 REQUEST AUDIT", "TRAVELER SERVICE \u00B7 AUDIT REQUEST"))
        ),
        tags$div(class = "inner-soft-box", style = "padding:0.95rem 1.05rem; margin-bottom:1rem;",
                 tags$div(style = "font-weight:800; font-size:0.98rem; color:#2B4C7E; margin-bottom:0.35rem;", tr("Cara Kerja Request Audit 15 Indikator (Wishlist 3 Minggu & Express 2\u00D724 Jam)", "How 15-Indicator Audit Requests Work (3-Week Wishlist & 48h Express)")),
                 tags$p(style = "font-size:0.82rem; line-height:1.6; color:var(--text-muted); margin-bottom:0.45rem;",
                        tr("Wisatawan cukup menyebutkan nama tempat wisata yang ingin dikunjungi, lalu tim Access Horizon akan mencari dan memverifikasi website resminya berdasarkan 15 indikator aksesibilitas:",
                           "Travelers simply enter the tourist destination they plan to visit; the Access Horizon team finds and verifies its official website against 15 accessibility indicators:")),
                 tags$ul(style = "font-size:0.8rem; line-height:1.6; color:var(--text-main); padding-left:1.15rem; margin:0;",
                         tags$li(tags$strong(tr("Wishlist Gratis (Rp 0 \u00B7 Estimasi 3 Minggu): ", "Free Wishlist (Rp 0 \u00B7 ~3 Weeks): ")), tr("Ajukan destinasi wisata baru yang belum tersedia di katalog untuk masuk antrean audit komunitas secara bertahap.", "Request new unlisted tourist sites to join the staggered community audit queue.")),
                         tags$li(tags$strong(tr("Express Audit 2\u00D724 Jam (Rp 75 Rb): ", "2\u00D724 Hr Express Audit (Rp 75 Rb): ")), tr("Layanan prioritas cepat bagi wisatawan yang membutuhkan hasil verifikasi 15 indikator dan bukti resmi sebelum berangkat berlibur.", "Fast-track priority verification of all 15 indicators with official source links before your trip."))
                 )
        ),
        tags$div(class = "split sp-6-6",
                 tags$div(
                   tags$div(style = "font-weight:800; font-size:0.9rem; margin-bottom:0.45rem;", tr("Ajukan Request Audit Destinasi:", "Submit Destination Audit Request:")),
                   textInput("req_dest_name", tr("Nama Destinasi & Kota:", "Destination Name & City:"), placeholder = tr("Contoh: Jatim Park 3 \u00B7 Batu", "e.g., Tokyo Skytree \u00B7 Tokyo"), width = "100%"),
                   textInput("req_dest_note", tr("Kebutuhan Akses / Catatan (Opsional):", "Access Needs / Notes (Optional):"), placeholder = tr("Contoh: Cek akses kursi roda (URL dicari tim kami)", "e.g., Check wheelchair access (we find the URL)"), width = "100%"),
                   radioButtons("req_dest_tier", tr("Pilih Jalur Layanan:", "Select Service Tier:"),
                                choices = setNames(c("Wishlist Gratis", "Express 2x24 Jam"),
                                                   c(tr("Wishlist Gratis (Antrean Komunitas \u00B13 Minggu)", "Free Wishlist (~3-Week Community Queue)"),
                                                     tr("Express Audit 2x24 Jam (Rp 75 Rb \u00B7 Prioritas)", "2x24 Hr Express Audit (Rp 75 Rb \u00B7 Priority)"))),
                                selected = pro_b2c_default()),
                   actionButton("btn_submit_audit_req", tr("Kirim Request Audit 15 Indikator", "Submit 15-Indicator Audit Request"), class = "btn-upgrade-cta")
                 ),
                 tags$div(uiOutput("b2c_req_queue_ui"))
        )
      )
    } else {
      low_df <- data_valid %>% filter(Persen < 50) %>% arrange(Persen)
      low_choices <- setNames(low_df$Destinasi, paste0(low_df$Destinasi, " (", tr_negara(low_df$Negara), " \u00B7 ", round(low_df$Persen, 1), "%)"))
      tagList(
        tags$div(style = "display:flex; justify-content:space-between; align-items:center; gap:0.5rem; margin-bottom:0.85rem; flex-wrap:wrap;",
                 actionButton("btn_pro_back", tr("\u2190 Kembali ke Daftar Paket", "\u2190 Back to Packages"), class = "btn-open-detail", style = "width:auto; margin:0; padding:0.4rem 0.85rem;"),
                 tags$span(style = "background:#DCFCE7; color:#166534; font-size:0.7rem; font-weight:800; padding:0.25rem 0.7rem; border-radius:99px;", tr("LAYANAN PENGELOLA DESTINASI", "SITE MANAGER SERVICE"))
        ),
        tags$div(class = "inner-soft-box", style = "padding:0.95rem 1.05rem; margin-bottom:1rem;",
                 tags$div(style = "font-weight:800; font-size:0.98rem; color:#0D9488; margin-bottom:0.35rem;", tr("Paket Laporan Perbaikan & Optimasi Halaman Aksesibilitas (Rp 500 Rb)", "Improvement Report & Accessibility Web Optimization Package (Rp 500 Rb)")),
                 tags$p(style = "font-size:0.82rem; line-height:1.6; color:var(--text-muted); margin-bottom:0.45rem;",
                        tr("Bagi pengelola destinasi yang skornya masih rendah di dasbor (< 50%), tersedia laporan gap 15 indikator terperinci serta panduan dan template pembuatan halaman Accessibility resmi di website pengelola.",
                           "For destination managers scoring below 50% on the dashboard, we provide a detailed 15-indicator gap report plus templates to publish a compliant official Accessibility web page.")),
                 tags$p(style = "font-size:0.82rem; line-height:1.6; color:var(--text-main); margin:0;",
                        tags$strong(tr("Syarat Sponsored Spotlight: ", "Sponsored Spotlight Requirement: ")), tr("Pengelola wajib melakukan optimasi keterbukaan informasi hingga skor minimal mencapai ", "Managers must improve published accessibility info until reaching at least "), tags$strong("\u2265 60%"), tr(" terlebih dahulu sebelum memenuhi syarat tampil di ", " before qualifying for a "), tags$strong("Sponsored Spotlight"), ".")
        ),
        tags$div(class = "split sp-6-6",
                 tags$div(
                   tags$div(style = "font-weight:800; font-size:0.9rem; margin-bottom:0.4rem;", tr("Cek Kelayakan Destinasi (Skor < 50%):", "Check Destination Eligibility (Score < 50%):")),
                   selectInput("b2b_low_dest", NULL, choices = low_choices, selected = low_choices[1], width = "100%", selectize = FALSE),
                   uiOutput("b2b_gap_diagnosis")
                 ),
                 tags$div(class = "inner-soft-box", style = "padding:0.95rem 1rem; display:flex; flex-direction:column; justify-content:space-between; gap:0.65rem;",
                          tags$div(
                            tags$div(style = "font-weight:800; font-size:0.9rem; color:#2B4C7E; margin-bottom:0.45rem;", tr("Yang Didapatkan Pengelola Destinasi:", "What Site Managers Receive:")),
                            tags$ul(style = "font-size:0.8rem; line-height:1.68; color:var(--text-main); padding-left:1.15rem; margin:0;",
                                    tags$li(tags$strong(tr("Laporan Gap 15 Indikator:", "15-Indicator Gap Report:")), tr(" Rincian bagian informasi mana saja yang masih kosong di website resmi.", " Exact breakdown of missing accessibility info on the official website.")),
                                    tags$li(tags$strong(tr("Panduan & Template Halaman Accessibility:", "Accessibility Page Guide & Template:")), tr(" Susunan konten siap pakai untuk indikator I1\u2013I4 (halaman khusus, navigasi, & kontak bantuan).", " Ready-to-use content structure for I1\u2013I4 (dedicated page, navigation, & support contact).")),
                                    tags$li(tags$strong(tr("Re-Audit & Kelayakan Spotlight:", "Re-Audit & Spotlight Eligibility:")), tr(" Penilaian ulang setelah perbaikan website agar lolos ambang skor \u2265 60%.", " Fresh verification after site updates to pass the \u2265 60% Spotlight threshold."))
                            )
                          ),
                          downloadButton("dl_sample_audit", tr("Download Contoh Laporan Gap (CSV)", "Download Sample Gap Report (CSV)"), class = "btn-upgrade-cta")
                 )
        )
      )
    }
  })

  observeEvent(input$btn_pick_wishlist, { pro_b2c_default("Wishlist Gratis"); pro_modal_step("b2c") })
  observeEvent(input$btn_pick_express,  { pro_b2c_default("Express 2x24 Jam"); pro_modal_step("b2c") })
  observeEvent(input$btn_pick_b2b,      { pro_modal_step("b2b") })
  observeEvent(input$btn_pro_back,      { pro_modal_step("list") })

  show_pricing_modal <- function() {
    pro_modal_step("list")
    showModal(modalDialog(
      title = uiOutput("pro_modal_title_ui", inline = TRUE),
      size = "l", easyClose = TRUE,
      uiOutput("pro_modal_body_ui"),
      footer = modalButton(if (lang() == "id") "Tutup" else "Close")
    ))
  }
  observeEvent(input$btn_open_upgrade_modal, { show_pricing_modal() })
  
  output$dl_sample_audit <- downloadHandler(
    filename = function() { paste0("Access_Horizon_Gap_Audit_", Sys.Date(), ".csv") },
    content  = function(file) {
      out <- data_utama %>% select(Negara, Kawasan, Kota, Destinasi, Jenis, Persen, Skor_Fisik, Skor_Sensorik, Skor_Layanan, Skor_Informasi, URL)
      write.csv(out, file, row.names = FALSE)
    }
  )
  
  # GLOBAL SEARCH HANDLER
  observeEvent(input$btn_global_search, {
    q <- tolower(trimws(input$global_search_q %||% ""))
    res <- if (!nzchar(q)) data_utama %>% arrange(desc(Persen)) %>% slice_head(n = 12)
    else filter(data_utama, grepl(q, tolower(Destinasi)) | grepl(q, tolower(Kota)) | grepl(q, tolower(Negara)) | grepl(q, tolower(Jenis)))
    
    showModal(modalDialog(
      title = tags$div(style = "font-weight:800; display:flex; align-items:center; gap:0.5rem;", svg_icon("search", 18, "#0D9488"),
                       if (nzchar(q)) paste0(tr("Hasil Pencarian: '", "Search Results: '"), input$global_search_q, "' (", nrow(res), ")") else tr("Destinasi Teratas", "Top Destinations")),
      size = "l", easyClose = TRUE,
      if (nrow(res) == 0) {
        tags$p(style = "padding:1rem; text-align:center; color:var(--text-muted);", tr("Tidak ditemukan destinasi dengan kata kunci tersebut.", "No destinations found matching that keyword."))
      } else {
        tags$div(
                 lapply(seq_len(min(nrow(res), 25)), function(i) {
                   r <- res[i, ]
                   bcol <- if (r$Is_BT) "#64748B" else if (r$Persen >= 75) "#0D9488" else if (r$Persen >= 45) "#D97706" else "#E11D48"
                   blbl <- if (r$Is_BT) "BT" else paste0(round(r$Persen, 1), "%")
                   tags$div(class = "rank-row",
                            onclick = sprintf("Shiny.setInputValue('open_dest_modal', '%s', {priority:'event'})", gsub("'", "\\\\'", r$Destinasi)),
                            tags$div(style = "display:flex; align-items:center; gap:0.7rem;",
                                     HTML(svg_flag_badge(r$Negara)),
                                     tags$div(tags$div(style = "font-weight:800; font-size:0.9rem;", r$Destinasi),
                                              tags$div(style = "font-size:0.73rem; color:var(--text-muted);", paste(r$Kota, "\u00B7", tr_negara(r$Negara))))
                            ),
                            tags$span(style = sprintf("background:%s; color:#FFF; padding:0.2rem 0.6rem; border-radius:99px; font-size:0.74rem; font-weight:800;", bcol), blbl)
                   )
                 })
        )
      },
      footer = modalButton(if (lang() == "id") "Tutup" else "Close")
    ))
  })
  
  # VIEW ROUTER
  output$dynamic_view <- renderUI({
    switch(current_menu(),
           overview = view_overview(), desc = view_desc(), heatmap = view_heatmap(),
           regresi = view_regresi(), katalog = view_katalog(), metode = view_metode(),
           bisnis = view_bisnis()
    )
  })
  
  # ============================================================================
  # VIEW 1: BERANDA (BALANCED SYMMETRICAL GRID!)
  # ============================================================================
  
  view_overview <- function() {
    eropa_r <- data_kawasan$Persen_Rata[data_kawasan$Kawasan == "Eropa"]
    asia_r  <- data_kawasan$Persen_Rata[data_kawasan$Kawasan == "Asia"]
    gap_r   <- round(eropa_r - asia_r, 1)
    indo_r  <- data_negara$Persen_Total[data_negara$Negara == "Indonesia"]
    
    # 3D Isometric-Shaded SVG Artworks inside KPI Cards (Like 3D Aviation Dashboard!)
    kpi_art <- list(
      pin    = '<svg width="92" height="68" viewBox="0 0 110 75" fill="none"><ellipse cx="78" cy="62" rx="18" ry="5" fill="rgba(0,0,0,0.22)"/><path d="M12 58 Q40 22 72 44" stroke="rgba(255,255,255,0.7)" stroke-width="2.5" stroke-dasharray="4 4"/><path d="M78 12c-9 0-16 7-16 16 0 12 16 28 16 28s16-16 16-28c0-9-7-16-16-16z" fill="url(#pGrad)" stroke="#FFF" stroke-width="2"/><circle cx="78" cy="28" r="6" fill="#FDE047"/><defs><linearGradient id="pGrad" x1="62" y1="12" x2="94" y2="56"><stop offset="0%" stop-color="#FFF" stop-opacity="0.9"/><stop offset="100%" stop-color="#CBD5E1" stop-opacity="0.45"/></linearGradient></defs></svg>',
      globe  = '<svg width="92" height="68" viewBox="0 0 110 75" fill="none"><ellipse cx="74" cy="64" rx="22" ry="5" fill="rgba(0,0,0,0.22)"/><circle cx="74" cy="36" r="24" fill="rgba(255,255,255,0.28)" stroke="#FFF" stroke-width="2"/><ellipse cx="74" cy="36" rx="12" ry="24" stroke="rgba(255,255,255,0.75)" stroke-width="1.5"/><path d="M48 44 Q74 18 100 32" stroke="#FDE047" stroke-width="2.5" stroke-linecap="round"/><circle cx="96" cy="32" r="4" fill="#FFF"/></svg>',
      search = '<svg width="92" height="68" viewBox="0 0 110 75" fill="none"><ellipse cx="72" cy="64" rx="22" ry="4" fill="rgba(0,0,0,0.2)"/><rect x="44" y="42" width="12" height="18" rx="4" fill="rgba(255,255,255,0.45)"/><rect x="61" y="28" width="12" height="32" rx="4" fill="rgba(255,255,255,0.68)"/><rect x="78" y="16" width="12" height="44" rx="4" fill="#FFF" opacity="0.88"/><path d="M35 45 L58 26 L75 32 L92 12" stroke="#162630" stroke-width="2.5" stroke-linecap="round" opacity="0.45"/></svg>',
      scale  = '<svg width="92" height="68" viewBox="0 0 110 75" fill="none"><ellipse cx="72" cy="64" rx="24" ry="5" fill="rgba(0,0,0,0.22)"/><path d="M46 54 L66 36 L80 44 L98 20" stroke="#FDE047" stroke-width="3.5" stroke-linecap="round" stroke-linejoin="round"/><circle cx="98" cy="20" r="5" fill="#FFF"/><path d="M46 54 L66 36 L80 44 L98 20 L98 58 L46 58 Z" fill="rgba(255,255,255,0.22)"/></svg>'
    )
    
    kpi <- function(cls, ic_name, num, lbl) {
      tags$div(class = paste("kpi-tile", cls),
               tags$div(class = "kpi-icon", svg_icon(ic_name, 22, "#FFFFFF")),
               tags$div(tags$div(class = "kpi-num", as.character(num)), tags$div(class = "kpi-lbl", lbl)),
               tags$div(class = "kpi-bg-art", HTML(kpi_art[[ic_name]]))
      )
    }
    
    tags$div(class = "stack",
             # ROW 1: 4 3D KPI CARDS
             tags$div(class = "kpi-grid",
                      kpi("kpi-teal",  "pin",    nrow(data_utama), t("kpi_dest")),
                      kpi("kpi-blue",  "globe",  length(unique(data_utama$Negara)), t("kpi_country")),
                      kpi("kpi-amber", "search", format(nrow(data_utama) * 15, big.mark = ".", decimal.mark = ","), t("kpi_tests")),
                      kpi("kpi-rose",  "scale",  paste0("+", gap_r, "%"), t("kpi_gap"))
             ),
             
             # ROW 2A: COUNTRY SELECTOR BAR ABOVE MAP & SHOWCASE CARDS
             tags$div(class = "country-top-bar",
                      tags$div(style = "display:flex; align-items:center; gap:0.5rem;",
                               svg_icon("compass", 18, "#1E7866"),
                               tags$span(style = "font-size:0.9rem; font-weight:800;", if (lang()=="id") "Pilih Profil Negara:" else "Select Country Profile:")
                      ),
                      uiOutput("country_chips")
             ),

             # ROW 2B: SYMMETRICAL 7:5 (Colorful Choropleth World Map Card | 3D Animated Landmark Showcase)
             tags$div(class = "split sp-7-5",
                      tags$div(class = "featured-card card-mint-sage",
                               tags$div(style = "display:flex; justify-content:space-between; align-items:center; gap:0.75rem; margin-bottom:0.45rem;",
                                        tags$div(
                                          tags$div(style = "font-size:1.05rem; font-weight:800; display:flex; align-items:center; gap:0.45rem;", svg_icon("compass", 18, "#1E7866"), t("explore_title")),
                                          tags$div(style = "font-size:0.76rem; color:var(--text-muted);", t("explore_sub"))
                                        ),
                                        tags$div(class = "thumb-3d-float", svg_icon("globe", 20, "#2B4C7E"))
                               ),
                               tags$div(class = "map-stage-wrap",
                                        withSpinner(plotlyOutput("chart_world_map", height = "22.5rem"), color = "#FFFFFF", type = 6),
                                        uiOutput("map_floating_badge"),
                                        tags$div(class = "map-zoom-dock",
                                                 tags$div(class = "map-zoom-pill",
                                                          tags$button(class = "map-zoom-btn", onclick = "zoomWorldMap(1.35)", title = tr("Perbesar", "Zoom In"), "+"),
                                                          tags$button(class = "map-zoom-btn", onclick = "zoomWorldMap(0.74)", title = tr("Perkecil", "Zoom Out"), "\u2212")
                                                 ),
                                                 tags$button(class = "map-reset-btn", onclick = "resetWorldMap()", title = tr("Reset Posisi Peta", "Reset Map View"), svg_icon("target", 15, "currentColor"))
                                        )
                               )
                      ),
                      withSpinner(uiOutput("landmark_showcase_card"), color = "#2B4C7E", type = 6)
             ),
             
             # ROW 3: SYMMETRICAL 6:6 (Executive Sapphire Curve Card | Spotlight Gauge Card)
             tags$div(class = "split sp-6-6",
                      tags$div(class = "featured-card card-cool-petrol",
                               tags$div(style = "display:flex; justify-content:space-between; align-items:center; gap:0.75rem; margin-bottom:0.5rem;",
                                        tags$div(
                                          tags$div(style = "font-size:1.05rem; font-weight:800;", if (lang()=="id") "Kurva Capaian 5 Dimensi (Eropa vs Asia)" else "5-Dimension Curve (Europe vs Asia)"),
                                          tags$div(style = "font-size:0.76rem; color:var(--text-muted);", if (lang()=="id") "Kejatuhan tajam pada dimensi Sensorik di Asia (14.2%)" else "Sharp sensory accessibility drop in Asia (14.2%)")
                                        ),
                                        tags$div(class = "thumb-3d-float", svg_icon("trend_up", 20, "#2B4C7E"))
                               ),
                               tags$div(class = "inner-soft-box",
                                        withSpinner(plotlyOutput("chart_overview_spline", height = "16.5rem"), color = "#2B4C7E", type = 6)
                               )
                      ),
                      tags$div(class = "featured-card", style = "display:flex; flex-direction:column; justify-content:space-between;",
                               tags$div(style = "display:flex; justify-content:space-between; align-items:center; gap:0.75rem;",
                                        tags$div(
                                          tags$div(style = "font-size:1.05rem; font-weight:800;", t("gauge_tit")),
                                          tags$div(style = "font-size:0.76rem; color:var(--text-muted);", t("gauge_sub"))
                                        ),
                                        tags$div(class = "spotlight-circle-badge", svg_icon("target", 22, "#1E293B"))
                               ),
                               withSpinner(plotlyOutput("chart_gauge_global", height = "11rem"), color = "#C8523B", type = 6),
                               tags$div(class = "inner-soft-box", style = "display:flex; flex-wrap:wrap; justify-content:space-around; gap:0.5rem; font-size:0.82rem;",
                                        tags$div(style = "text-align:center;", tags$div(style = "color:var(--text-muted); font-size:0.72rem;", tr("Eropa (40)", "Europe (40)")), tags$b(style = "color:#2B4C7E; font-size:0.95rem;", paste0(eropa_r, "%"))),
                                        tags$div(style = "text-align:center;", tags$div(style = "color:var(--text-muted); font-size:0.72rem;", "Asia (40)"),  tags$b(style = "color:#B47B1E; font-size:0.95rem;", paste0(asia_r, "%"))),
                                        tags$div(style = "text-align:center;", tags$div(style = "color:var(--text-muted); font-size:0.72rem;", "Indonesia (10)"), tags$b(style = "color:#C8523B; font-size:0.95rem;", paste0(indo_r, "%")))
                               )
                      )
             )
    )
  }
  
  output$chart_overview_spline <- renderPlotly({
    pal <- pal_colors()
    dims <- if (identical(lang(), "id")) c("Informasi Web", "Layanan", "Fisik", "Transportasi", "Sensorik") else c("Web Info", "Service", "Physical", "Transport", "Sensory")
    eu <- filter(data_kawasan, Kawasan == "Eropa"); as <- filter(data_kawasan, Kawasan == "Asia")
    eu_v <- c(eu$Informasi, eu$Layanan, eu$Fisik, eu$Transportasi, eu$Sensorik)
    as_v <- c(as$Informasi, as$Layanan, as$Fisik, as$Transportasi, as$Sensorik)
    
    plot_ly(x = factor(dims, levels = dims)) %>%
      add_trace(y = eu_v, name = tr("Eropa (71.8%)", "Europe (71.8%)"), type = "scatter", mode = "lines+markers",
                line = list(shape = "spline", color = pal$eropa, width = 3.2), marker = list(size = 8, color = pal$eropa),
                fill = "tozeroy", fillcolor = hex2rgba(pal$eropa, 0.14)) %>%
      add_trace(y = as_v, name = "Asia (43.0%)", type = "scatter", mode = "lines+markers",
                line = list(shape = "spline", color = pal$asia, width = 3.2), marker = list(size = 8, color = pal$asia),
                fill = "tozeroy", fillcolor = hex2rgba(pal$asia, 0.16)) %>%
      layout(xaxis = list(title = "", tickfont = list(size = 10)), yaxis = list(title = "%", range = c(0, 105)), legend = list(orientation = "h", y = -0.32), margin = list(l = 10, r = 10, t = 10, b = 60)) %>%
      plotly_theme()
  })
  
  output$country_chips <- renderUI({
    act <- active_country()
    tags$div(class = "chip-row",
             lapply(negara_list, function(n) {
               tags$span(
                 class = paste("country-pill-chip", if (n == act) "active" else ""),
                 onclick = sprintf("Shiny.setInputValue('quick_country', '%s');", n),
                 HTML(svg_flag_badge(n)), tags$span(tr_negara(n))
               )
             })
    )
  })
  
  output$landmark_showcase_card <- renderUI({
    neg <- active_country(); r <- filter(data_negara, Negara == neg); pal <- pal_colors()
    neg_lbl <- tr_negara(neg)
    cap_badge <- if (r$Persen_Total >= 75) c("Top Tier", "#2B4C7E") else if (r$Persen_Total >= 50) c(tr("Menengah", "Moderate"), "#B47B1E") else c(tr("Darurat Info", "Critical Gap"), pal$bad)
    landmark_sub <- switch(neg,
      "Prancis" = tr("Notre-Dame, Menara Eiffel, Louvre & Versailles", "Notre-Dame, Eiffel Tower, Louvre & Versailles"),
      "Inggris" = "British Museum, Big Ben & Tower of London",
      "Italia"  = tr("Colosseum, Vatikan & Galeri Uffizi", "Colosseum, Vatican Museums & Uffizi Gallery"),
      "Spanyol" = "Sagrada Familia, Alhambra & Prado",
      "Jepang"  = tr("Kiyomizu-dera, Kuil Senso-ji & Hiroshima", "Kiyomizu-dera, Senso-ji Temple & Hiroshima"),
      "Korea Selatan" = "Gyeongbokgung, N Seoul Tower & Bukchon",
      "Singapura" = "Marina Bay, Gardens by the Bay & USS",
      "Indonesia" = "Monas, Borobudur, Prambanan & Bali"
    )
    dim_vals <- if (identical(lang(), "id")) {
      c(Fisik = r$Fisik, Sensorik = r$Sensorik, Layanan = r$Layanan, Transp. = r$Transportasi, InfoWeb = r$Informasi)
    } else {
      c(Physical = r$Fisik, Sensory = r$Sensorik, Service = r$Layanan, Transp. = r$Transportasi, WebInfo = r$Informasi)
    }
    dim_cols <- setNames(c("#0D9488", "#6366F1", "#0284C7", "#EA580C", "#DB2777"), names(dim_vals))
    bars <- lapply(names(dim_vals), function(d) {
      v <- dim_vals[[d]]
      tags$div(
        tags$div(style = "display:flex; justify-content:space-between; font-size:0.78rem; margin-bottom:0.18rem;", tags$span(style = "font-weight:700;", d), tags$b(paste0(v, "%"))),
        tags$div(class = "dim-track", tags$div(class = "dim-fill", style = sprintf("width:%d%%; background:%s;", as.integer(round(v)), dim_cols[[d]])))
      )
    })
    
    tags$div(class = "country-showcase-panel",
             tags$div(class = "landmark-hero-box",
                      HTML(get_landmark_svg(neg)),
                      tags$div(class = "landmark-overlay",
                               tags$div(style = "display:flex; justify-content:space-between; align-items:center;",
                                        tags$span(style = "background:rgba(255,255,255,0.22); backdrop-filter:blur(6px); padding:0.25rem 0.65rem; border-radius:99px; font-size:0.72rem; font-weight:800; display:inline-flex; align-items:center; gap:0.4rem;", HTML(svg_flag_badge(neg)), toupper(tr_kawasan(r$Kawasan))),
                                        tags$span(style = sprintf("background:%s; padding:0.25rem 0.65rem; border-radius:99px; font-size:0.72rem; font-weight:800;", cap_badge[2]), cap_badge[1])
                               ),
                               tags$div(tags$div(style = "font-size:1.55rem; font-weight:800; line-height:1.15;", neg_lbl), tags$div(style = "font-size:0.78rem; opacity:0.9;", landmark_sub))
                      )
             ),
             tags$div(style = "padding:1.2rem; display:flex; flex-direction:column; gap:0.75rem; flex:1; justify-content:space-between;",
                      tags$div(style = "display:flex; justify-content:space-between; align-items:center; padding-bottom:0.65rem; border-bottom:1px solid var(--border-subtle);",
                               tags$div(tags$div(style = "font-size:0.7rem; color:var(--text-muted); font-weight:700;", tr("RATA-RATA SKOR", "AVERAGE SCORE")),
                                        tags$div(style = sprintf("font-size:1.8rem; font-weight:800; color:%s;", cap_badge[2]), paste0(r$Persen_Total, "%"))),
                               tags$div(style = "text-align:right;", tags$div(style = "font-size:0.7rem; color:var(--text-muted);", tr("Destinasi Valid", "Valid Destinations")),
                                        tags$div(style = "font-size:1rem; font-weight:800;", paste0(r$Jml_Valid, " / ", r$Jml_Destinasi)))
                      ),
                      tags$div(class = "inner-soft-box", style = "display:flex; flex-direction:column; gap:0.55rem;", bars),
                      tags$button(class = "btn-open-detail",
                                  onclick = sprintf("Shiny.setInputValue('open_country_katalog', '%s', {priority:'event'}); window.scrollTo({top: 0, behavior: 'smooth'});", gsub("'", "\\\\'", neg)),
                                  paste0(tr("Lihat 10 Destinasi di ", "View 10 Destinations in "), neg_lbl))
             )
    )
  })
  
  output$map_floating_badge <- renderUI({
    neg <- active_country()
    r <- filter(data_negara, Negara == neg)
    tier_lbl <- if (r$Persen_Total >= 75) "Top Tier" else if (r$Persen_Total >= 50) tr("Menengah", "Moderate") else tr("Darurat Info", "Critical Gap")
    tags$div(class = "map-float-card",
             tags$div(style = "font-size:1.35rem; font-weight:800; line-height:1;", paste0(r$Persen_Total, "%")),
             tags$div(
               tags$div(style = "font-size:0.78rem; font-weight:800; display:flex; align-items:center; gap:0.35rem;", HTML(svg_flag_badge(neg)), tr_negara(neg)),
               tags$div(style = "font-size:0.66rem; opacity:0.75; font-weight:600;", paste(tier_lbl, "\u00B7", tr_kawasan(r$Kawasan)))
             )
    )
  })

  output$chart_world_map <- renderPlotly({
    df <- data_negara; cur_c <- isolate(active_country()); pal <- pal_colors()
    df$Negara_Disp <- tr_negara(df$Negara)
    df$is_active <- df$Negara == cur_c
    df$pin_size  <- ifelse(df$is_active, 20, 14)
    df$ring_col  <- ifelse(df$is_active, "#F97316", "#FFFFFF")
    df$ring_w    <- ifelse(df$is_active, 3.2, 2.2)
    h_tpl <- if (identical(lang(), "id")) {
      "<b>%{customdata[2]} (%{customdata[3]}%)</b><br>Fisik: %{customdata[0]}% | Sensorik: %{customdata[1]}%<extra></extra>"
    } else {
      "<b>%{customdata[2]} (%{customdata[3]}%)</b><br>Physical: %{customdata[0]}% | Sensory: %{customdata[1]}%<extra></extra>"
    }
    plot_ly(source = "world_map_src") %>%
      add_trace(
        data = df, type = "choropleth", locations = ~ISO3, z = ~Persen_Total, key = ~Negara,
        colorscale = list(list(0, "#EA580C"), list(0.5, "#FBBF24"), list(1, "#1D4ED8")),
        zmin = 10, zmax = 95,
        marker = list(line = list(color = "#FFFFFF", width = 1)),
        showscale = FALSE,
        hoverinfo = "skip"
      ) %>%
      add_trace(
        data = df, type = "scattergeo", mode = "markers+text", key = ~Negara,
        lat = ~Lat, lon = ~Lon, text = ~paste0(Negara_Disp, " ", Persen_Total, "%"),
        textposition = ~LabelPos,
        textfont = list(size = 10, color = if (dark_mode() || hc_mode()) "#F8FAFC" else "#0F172A", family = "DM Sans, sans-serif"),
        marker = list(
          size = ~pin_size, color = ~Persen_Total,
          colorscale = list(list(0, "#EA580C"), list(0.5, "#FBBF24"), list(1, "#1D4ED8")),
          cmin = 10, cmax = 95,
          line = list(color = ~ring_col, width = ~ring_w),
          showscale = TRUE,
          colorbar = list(
            title = list(text = "%", font = list(color = "#FFFFFF", size = 11)),
            len = 0.50, y = 0.72, thickness = 11, outlinewidth = 0, x = 0.99,
            tickfont = list(size = 9.5, color = "#FFFFFF")
          )
        ),
        hovertemplate = h_tpl,
        customdata = ~cbind(Fisik, Sensorik, Negara_Disp, Persen_Total),
        showlegend = FALSE
      ) %>%
      layout(
        dragmode = "pan",
        hoverdistance = 12,
        geo = list(
          projection = list(type = "equirectangular", scale = 1.85),
          center = list(lon = 68, lat = 26),
          bgcolor = "rgba(0,0,0,0)",
          showframe = FALSE,
          showland = TRUE, landcolor = if (dark_mode() || hc_mode()) "#334155" else "#F4F7FB",
          showocean = TRUE, oceancolor = "rgba(0,0,0,0)",
          showcountries = TRUE, countrycolor = if (dark_mode() || hc_mode()) "#475569" else "#CBD5E1",
          showcoastlines = TRUE, coastlinecolor = if (dark_mode() || hc_mode()) "#475569" else "#B6D2E6"
        ),
        margin = list(l = 0, r = 0, t = 0, b = 0)
      ) %>%
      plotly_theme() %>%
      config(displayModeBar = FALSE, responsive = TRUE, scrollZoom = FALSE, doubleClick = FALSE) %>%
      event_register("plotly_click")
  })

  observeEvent(active_country(), {
    if (!identical(current_menu(), "overview")) return()
    is_act <- data_negara$Negara == active_country()
    ps <- ifelse(is_act, 20, 14)
    rc <- ifelse(is_act, "#F97316", "#FFFFFF")
    rw <- ifelse(is_act, 3.2, 2.2)
    plotlyProxy("chart_world_map", session) %>%
      plotlyProxyInvoke("restyle", list("marker.size" = list(ps), "marker.line.color" = list(rc), "marker.line.width" = list(rw)), list(1L))
  }, ignoreInit = TRUE)
  
  output$chart_gauge_global <- renderPlotly({
    global_avg <- round(mean(data_valid$Persen, na.rm = TRUE), 1); pal <- pal_colors()
    plot_ly(
      type = "indicator", mode = "gauge+number", value = global_avg, number = list(suffix = "%", font = list(size = 28, weight = "bold")),
      gauge = list(axis = list(range = list(0, 100)), bar = list(color = pal$good, thickness = 0.72), bgcolor = "rgba(148,163,184,0.18)",
                   steps = list(list(range = c(0, 40), color = hex2rgba(pal$bad, 0.25)), list(range = c(40, 70), color = "rgba(245, 158, 11, 0.22)"), list(range = c(70, 100), color = hex2rgba(pal$good, 0.22))))
    ) %>% layout(margin = list(l = 20, r = 20, t = 20, b = 5)) %>% plotly_theme()
  })
  
  # ============================================================================
  # VIEW 2: VISUALISASI DESKRIPTIF
  # ============================================================================
  
  view_desc <- function() {
    tagList(
      tags$div(class = "split sp-6-6",
               tags$div(class = "featured-card",
                        tags$div(style = "font-size:1.05rem; font-weight:800;", if (lang() == "id") "Peringkat Skor Aksesibilitas 8 Negara (%)" else "Country Accessibility Leaderboard (%)"),
                        tags$div(style = "font-size:0.78rem; color:var(--text-muted); margin-bottom:0.5rem;", tr("Prancis unggul di 79.3%; Indonesia tertinggal di 12.0%", "France leads at 79.3%; Indonesia trails at 12.0%")),
                        withSpinner(plotlyOutput("chart_country_rank", height = "21rem"), color = "#2B4C7E", type = 6)
               ),
               tags$div(class = "featured-card",
                        tags$div(style = "font-size:1.05rem; font-weight:800;", if (lang() == "id") "Radar 5 Dimensi: Eropa vs Asia" else "5-Dimension Radar: Europe vs Asia"),
                        tags$div(style = "font-size:0.78rem; color:var(--text-muted); margin-bottom:0.5rem;", tr("Kesenjangan terbesar pada dimensi Sensorik (64.1% vs 14.2%)", "Largest gap appears in the Sensory dimension (64.1% vs 14.2%)")),
                        withSpinner(plotlyOutput("chart_radar_region", height = "21rem"), color = "#2B4C7E", type = 6)
               )
      ),
      tags$div(style = "margin-top:1.25rem;"),
      tags$div(class = "featured-card card-cool-petrol",
               tags$div(style = "display:flex; justify-content:space-between; align-items:center; gap:0.75rem; margin-bottom:0.5rem;",
                        tags$div(
                          tags$div(style = "font-size:1.05rem; font-weight:800;", if (lang() == "id") "Kurva Perbandingan 5 Dimensi: Kawasan & Negara Pembanding" else "5-Dimension Comparison Curve: Regions & Benchmark Countries"),
                          tags$div(style = "font-size:0.78rem; color:var(--text-muted);", if (lang() == "id") "Klik legenda di bawah grafik untuk membandingkan kurva Eropa, Asia, Prancis, Jepang, Singapura, dan Indonesia" else "Click legend items to compare Europe, Asia, France, Japan, Singapore, and Indonesia")
                        ),
                        tags$div(class = "thumb-3d-float", svg_icon("trend_up", 20, "#2B4C7E"))
               ),
               tags$div(class = "inner-soft-box",
                        withSpinner(plotlyOutput("chart_desc_comparison_curve", height = "20rem"), color = "#2B4C7E", type = 6)
               )
      ),
      tags$div(style = "margin-top:1.25rem;"),
      tags$div(class = "split sp-6-6",
               tags$div(class = "featured-card",
                        tags$div(style = "font-size:1.05rem; font-weight:800;", if (lang() == "id") "Sebaran Skor per Kategori Destinasi (Boxplot)" else "Score Distribution by Destination Type"),
                        withSpinner(plotlyOutput("chart_boxplot_jenis", height = "20rem"), color = "#2B4C7E", type = 6)
               ),
               tags$div(class = "featured-card",
                        tags$div(style = "font-size:1.05rem; font-weight:800; margin-bottom:0.75rem;", if (lang() == "id") "Tabel Statistik Deskriptif per Negara" else "Descriptive Summary Statistics"),
                        tags$div(class = "inner-soft-box hscroll", style = "padding:0.65rem;",
                                 withSpinner(DTOutput("tabel_stat_deskriptif"), color = "#2B4C7E", type = 6)
                        )
               )
      )
    )
  }

  output$chart_desc_comparison_curve <- renderPlotly({
    pal <- pal_colors()
    dims <- c("Fisik", "Sensorik", "Layanan", "Transportasi", "Informasi")
    dims_lbl <- if (identical(lang(), "id")) dims else c("Physical", "Sensory", "Service", "Transport", "Web Info")
    eropa_v <- as.numeric(filter(data_kawasan, Kawasan == "Eropa")[1, dims])
    asia_v  <- as.numeric(filter(data_kawasan, Kawasan == "Asia")[1, dims])
    fr_v    <- as.numeric(filter(data_negara, Negara == "Prancis")[1, dims])
    jp_v    <- as.numeric(filter(data_negara, Negara == "Jepang")[1, dims])
    sg_v    <- as.numeric(filter(data_negara, Negara == "Singapura")[1, dims])
    id_v    <- as.numeric(filter(data_negara, Negara == "Indonesia")[1, dims])
    plot_ly(x = factor(dims_lbl, levels = dims_lbl)) %>%
      add_trace(y = eropa_v, name = tr("Rata-rata Eropa", "Europe Mean"), type = "scatter", mode = "lines+markers",
                line = list(color = pal$eropa, width = 3.5, shape = "spline"), marker = list(size = 9)) %>%
      add_trace(y = asia_v, name = tr("Rata-rata Asia", "Asia Mean"), type = "scatter", mode = "lines+markers",
                line = list(color = pal$asia, width = 3.5, shape = "spline"), marker = list(size = 9)) %>%
      add_trace(y = fr_v, name = tr("Prancis (Tertinggi)", "France (Highest)"), type = "scatter", mode = "lines+markers",
                line = list(color = "#0D9488", width = 2.4, dash = "dot", shape = "spline"), marker = list(size = 7)) %>%
      add_trace(y = jp_v, name = tr("Jepang", "Japan"), type = "scatter", mode = "lines+markers",
                line = list(color = "#E11D48", width = 2.2, dash = "dash", shape = "spline"), marker = list(size = 7), visible = "legendonly") %>%
      add_trace(y = sg_v, name = tr("Singapura", "Singapore"), type = "scatter", mode = "lines+markers",
                line = list(color = "#059669", width = 2.2, dash = "dash", shape = "spline"), marker = list(size = 7), visible = "legendonly") %>%
      add_trace(y = id_v, name = tr("Indonesia (Terendah)", "Indonesia (Lowest)"), type = "scatter", mode = "lines+markers",
                line = list(color = "#DC2626", width = 2.8, dash = "dot", shape = "spline"), marker = list(size = 8)) %>%
      layout(
        xaxis = list(title = ""), yaxis = list(title = tr("Kepatuhan (%)", "Compliance (%)"), range = c(0, 108)),
        legend = list(orientation = "h", y = -0.22), margin = list(l = 12, r = 12, t = 12, b = 55)
      ) %>% plotly_theme()
  })
  
  output$chart_country_rank <- renderPlotly({
    df <- data_negara %>% arrange(Persen_Total) %>% mutate(Negara_Disp = tr_negara(Negara))
    cols <- if (cb_mode()) ifelse(df$Kawasan == "Eropa", "#0072B2", "#E69F00") else unname(country_theme_colors[df$Negara])
    plot_ly(df, x = ~Persen_Total, y = ~factor(Negara_Disp, levels = Negara_Disp), type = "bar", orientation = "h",
            marker = list(color = cols), text = ~paste0(Persen_Total, "%"), textposition = "outside") %>%
      layout(xaxis = list(title = "%", range = c(0, 95)), yaxis = list(title = ""), margin = list(l = 10, r = 35, t = 10, b = 30)) %>%
      plotly_theme()
  })
  
  output$chart_radar_region <- renderPlotly({
    pal <- pal_colors()
    thetas <- if (identical(lang(), "id")) c("Fisik", "Sensorik", "Layanan", "Transportasi", "Informasi", "Fisik") else c("Physical", "Sensory", "Service", "Transport", "Web Info", "Physical")
    eropa_v <- with(filter(data_kawasan, Kawasan == "Eropa"), c(Fisik, Sensorik, Layanan, Transportasi, Informasi, Fisik))
    asia_v  <- with(filter(data_kawasan, Kawasan == "Asia"),  c(Fisik, Sensorik, Layanan, Transportasi, Informasi, Fisik))
    plot_ly(type = "scatterpolar", fill = "toself") %>%
      add_trace(r = eropa_v, theta = thetas, name = tr("Eropa (71.8%)", "Europe (71.8%)"), line = list(color = pal$eropa, width = 3), fillcolor = hex2rgba(pal$eropa, 0.25)) %>%
      add_trace(r = asia_v,  theta = thetas, name = "Asia (43.0%)",  line = list(color = pal$asia,  width = 3), fillcolor = hex2rgba(pal$asia, 0.25)) %>%
      layout(polar = list(radialaxis = list(visible = TRUE, range = c(0, 100))), legend = list(orientation = "h", y = -0.15), margin = list(l = 25, r = 25, t = 10, b = 30)) %>%
      plotly_theme()
  })
  
  output$chart_boxplot_jenis <- renderPlotly({
    pal <- pal_colors()
    df_box <- data_valid %>% mutate(Kat_Disp = tr_kat(Kategori_Wisata), Kaw_Disp = tr_kawasan(Kawasan))
    col_map <- setNames(c(pal$eropa, pal$asia), c(tr_kawasan("Eropa"), tr_kawasan("Asia")))
    plot_ly(df_box, y = ~Kat_Disp, x = ~Persen, color = ~Kaw_Disp, colors = col_map, type = "box") %>%
      layout(boxmode = "group", xaxis = list(title = tr("% Skor Aksesibilitas", "% Accessibility Score"), range = c(0, 105)), yaxis = list(title = ""), legend = list(orientation = "h", y = -0.2), margin = list(l = 10, r = 10, t = 10, b = 45)) %>%
      plotly_theme()
  })
  
  output$tabel_stat_deskriptif <- renderDT({
    df_tab <- data_negara %>%
      mutate(Negara = tr_negara(Negara), Kawasan = tr_kawasan(Kawasan)) %>%
      select(Negara, Kawasan, Jml_Valid, Persen_Total, Median_Pct, Min_Pct, Max_Pct, SD_Pct)
    names(df_tab) <- if (identical(lang(), "id")) {
      c("Negara", "Kawasan", "N Valid", "Mean (%)", "Median (%)", "Min (%)", "Max (%)", "SD")
    } else {
      c("Country", "Region", "Valid N", "Mean (%)", "Median (%)", "Min (%)", "Max (%)", "SD")
    }
    datatable(df_tab, rownames = FALSE, options = list(dom = "t", paging = FALSE, scrollX = TRUE), class = "stripe hover compact")
  })
  
  # ============================================================================
  # VIEW 3: MATRIKS HEATMAP
  # ============================================================================
  
  view_heatmap <- function() {
    hm_choices <- c(
      setNames(c("Eropa", "Asia"), c(tr("Kawasan Eropa (40)", "Europe Region (40)"), tr("Kawasan Asia (40)", "Asia Region (40)"))),
      setNames(negara_list, tr_negara(negara_list))
    )
    tagList(
      uiOutput("heatmap_diag_cards"),
      tags$div(style = "margin-top:1.25rem;"),
      tags$div(class = "featured-card",
               tags$div(style = "display:flex; flex-wrap:wrap; justify-content:space-between; align-items:center; gap:0.75rem; margin-bottom:0.85rem;",
                        tags$div(tags$div(style = "font-size:1.05rem; font-weight:800;", tr("Matriks Ketersediaan 15 Indikator per Destinasi", "15-Indicator Availability Matrix per Destination")),
                                 tags$div(style = "font-size:0.78rem; color:var(--text-muted);", tr("Filter per kawasan atau negara agar seluruh baris terbaca jelas", "Filter by region or country so every destination row remains legible"))),
                        selectInput("filter_hm_negara", NULL, choices = hm_choices, selected = "Eropa", width = "15rem", selectize = FALSE)
               ),
               tags$div(class = "hscroll", withSpinner(plotlyOutput("chart_full_heatmap", height = "38rem"), color = "#0D9488", type = 6))
      ),
      tags$div(style = "margin-top:1.25rem;"),
      tags$div(class = "featured-card",
               tags$div(style = "font-size:1.05rem; font-weight:800;", tr("Ketersediaan per Indikator dari 79 Destinasi Valid (%)", "Availability by Indicator across 79 Valid Destinations (%)")),
               withSpinner(plotlyOutput("chart_bar_indikator_all", height = "18rem"), color = "#0D9488", type = 6)
      )
    )
  }

  output$heatmap_diag_cards <- renderUI({
    pct <- sapply(all_indicators, function(col) round(sum(data_valid[[col]], na.rm = TRUE) / nrow(data_valid) * 100, 1))
    labs_map <- if (lang() == "id") ind_labels_id else ind_labels_en
    df_d <- data.frame(Kode = names(pct), Nama = unname(labs_map[names(pct)]), Pct = unname(pct), stringsAsFactors = FALSE) %>% arrange(desc(Pct))
    top3 <- head(df_d, 3); bot3 <- tail(df_d, 3) %>% arrange(Pct)
    is_id <- lang() == "id"
    mk_list <- function(sub_df, col_hex) {
      lapply(seq_len(nrow(sub_df)), function(i) {
        tags$div(style = "display:flex; justify-content:space-between; align-items:center; padding:0.35rem 0; border-bottom:1px solid var(--border-subtle); font-size:0.82rem;",
                 tags$span(tags$strong(paste0(sub_df$Kode[i], " · ")), sub_df$Nama[i]),
                 tags$span(style = sprintf("font-weight:800; color:%s;", col_hex), paste0(sub_df$Pct[i], "%")))
      })
    }
    tags$div(class = "split sp-6-6",
             tags$div(class = "featured-card",
                      tags$div(style = "display:flex; align-items:center; gap:0.5rem; font-size:0.98rem; font-weight:800; color:#0D9488; margin-bottom:0.35rem;",
                               svg_icon("check", 17, "#0D9488"),
                               if (is_id) "Diagnostik: 3 Indikator Paling Terpenuhi" else "Diagnostic: Top 3 Widely Available Indicators"),
                      tags$div(style = "font-size:0.75rem; color:var(--text-muted); margin-bottom:0.55rem;",
                               if (is_id) "Informasi dasar situs web dan akses fisik umum sudah relatif tersedia" else "Core website pages and basic physical paths show highest adoption"),
                      tags$div(class = "inner-soft-box", style = "padding:0.55rem 0.85rem;", mk_list(top3, "#0D9488"))
             ),
             tags$div(class = "featured-card",
                      tags$div(style = "display:flex; align-items:center; gap:0.5rem; font-size:0.98rem; font-weight:800; color:#C8523B; margin-bottom:0.35rem;",
                               svg_icon("sliders", 17, "#C8523B"),
                               if (is_id) "Diagnostik Akar Masalah: 3 Indikator Paling Krisis" else "Root-Cause Diagnostic: 3 Most Critical Gaps"),
                      tags$div(style = "font-size:0.75rem; color:var(--text-muted); margin-bottom:0.55rem;",
                               if (is_id) "Penyebab utama anjloknya skor Asia & Indonesia berasal dari layanan sensorik" else "Sensory inclusion gaps explain most of the drop across Asian destinations"),
                      tags$div(class = "inner-soft-box", style = "padding:0.55rem 0.85rem;", mk_list(bot3, "#C8523B"))
             )
    )
  })
  
  output$chart_full_heatmap <- renderPlotly({
    sel <- input$filter_hm_negara %||% "Eropa"
    df <- if (sel %in% c("Eropa", "Asia")) filter(data_utama, Kawasan == sel) %>% arrange(desc(Persen)) else filter(data_utama, Negara == sel) %>% arrange(desc(Persen))
    z_mat <- as.matrix(df[, all_indicators, drop = FALSE]); z_mat[is.na(z_mat)] <- -1
    y_labels <- paste0(tr_negara(df$Negara), " \u00B7 ", df$Destinasi)
    labs_map <- if (lang() == "id") ind_labels_id else ind_labels_en
    x_labels <- labs_map[all_indicators]
    pal <- pal_colors()
    cscale <- list(list(0, "#94A3B8"), list(0.5, pal$bad), list(1, pal$good))
    plot_ly(z = z_mat, x = x_labels, y = y_labels, type = "heatmap", colorscale = cscale, zmin = -1, zmax = 1, showscale = FALSE, xgap = 2, ygap = 2) %>%
      layout(xaxis = list(title = "", tickangle = -35, tickfont = list(size = 10)), yaxis = list(title = "", autorange = "reversed", tickfont = list(size = 10)), margin = list(l = 10, r = 10, t = 10, b = 95)) %>%
      plotly_theme()
  })
  
  output$chart_bar_indikator_all <- renderPlotly({
    pct <- sapply(all_indicators, function(col) round(sum(data_valid[[col]], na.rm = TRUE) / nrow(data_valid) * 100, 1))
    labs_map <- if (lang() == "id") ind_labels_id else ind_labels_en
    df_bar <- data.frame(Indikator = labs_map[all_indicators], Persen = pct) %>% arrange(desc(Persen))
    pal <- pal_colors()
    cols <- ifelse(df_bar$Persen >= 65, pal$good, ifelse(df_bar$Persen >= 40, "#F59E0B", pal$bad))
    plot_ly(df_bar, x = ~reorder(Indikator, Persen), y = ~Persen, type = "bar", marker = list(color = cols)) %>%
      layout(xaxis = list(title = "", tickangle = -35, tickfont = list(size = 10)), yaxis = list(title = "%", range = c(0, 105)), margin = list(l = 10, r = 10, t = 10, b = 95)) %>%
      plotly_theme()
  })
  
  # ============================================================================
  # VIEW 4: ANALISIS REGRESI OLS
  # ============================================================================
  
  view_regresi <- function() {
    mod_choices <- setNames(
      c("m1", "m2", "m3", "m4"),
      c(
        tr("Model 1: Kanal Digital (I1-I4) -> Skor Non-Digital (0-11)", "Model 1: Digital Channels (I1-I4) -> Non-Digital Score (0-11)"),
        tr("Model 2: Fasilitas Fisik (F1-F5) -> Skor Non-Fisik (%)", "Model 2: Physical Facilities (F1-F5) -> Non-Physical Score (%)"),
        tr("Model 3: Layanan Sensorik (S1-S3) -> Skor Non-Sensorik (%)", "Model 3: Sensory Services (S1-S3) -> Non-Sensory Score (%)"),
        tr("Model 4: Dummy Kawasan (Eropa vs Asia) -> Total Skor (0-15)", "Model 4: Region Dummy (Europe vs Asia) -> Total Score (0-15)")
      )
    )
    tagList(
      tags$div(class = "featured-card", style = "margin-bottom:1.25rem;",
               tags$div(style = "display:flex; flex-wrap:wrap; justify-content:space-between; align-items:center; gap:0.75rem;",
                        tags$div(tags$div(style = "font-size:1.1rem; font-weight:800;", tr("Pemodelan Regresi Linier OLS (N = 79 Valid · Bebas Tautologi)", "OLS Linear Regression Modeling (N = 79 Valid · Tautology-Free)")),
                                 tags$div(style = "font-size:0.8rem; color:var(--text-muted);", tr("Variabel X dan Y dipisahkan secara ketat agar X tidak menjadi bagian dari rumus penghitungan Y", "Variables X and Y are strictly separated so X is not embedded in Y's formula"))),
                        tags$div(style = "flex:1 1 18rem; max-width:28rem; min-width:0;",
                                 selectInput("sel_reg_mod", NULL, choices = mod_choices, selected = "m1", width = "100%", selectize = FALSE)
                        )
               )
      ),
      uiOutput("regresi_kpi_cards"),
      tags$div(style = "margin-top:1.25rem;"),
      tags$div(class = "split sp-7-5",
               tags$div(class = "featured-card",
                        tags$div(style = "font-size:1.05rem; font-weight:800; margin-bottom:0.35rem;", uiOutput("reg_plot_title")),
                        withSpinner(plotlyOutput("chart_scatter_reg", height = "23rem"), color = "#0D9488", type = 6)
               ),
               tags$div(class = "featured-card",
                        tags$div(style = "font-size:1.05rem; font-weight:800; margin-bottom:0.65rem;", tr("Tabel Koefisien Model (OLS)", "OLS Model Coefficient Table")),
                        tags$div(class = "inner-soft-box hscroll", style = "padding:0.7rem;",
                                 withSpinner(DTOutput("tabel_reg_coef"), color = "#2B4C7E", type = 6)
                        ),
                        tags$div(style = "font-size:0.74rem; color:var(--text-muted); margin-top:0.65rem; line-height:1.5;",
                                 tr("Keterangan: *** menandakan signifikansi statistik kuat pada taraf nyata p < 0.001.",
                                    "Note: *** indicates strong statistical significance at p < 0.001."))
               )
      )
    )
  }
  
  reg_engine <- reactive({
    df <- data_valid; mod <- input$sel_reg_mod %||% "m1"
    if (mod == "m1") {
      xv <- df$Skor_Informasi
      yv <- df$Total_1 - df$Skor_Informasi
      xl <- tr("Skor Kanal Digital (I1-I4, 0-4)", "Digital Channel Score (I1-I4, 0-4)")
      yl <- tr("Skor Layanan & Lapangan Non-Digital (0-11)", "Non-Digital Services & Site Score (0-11)")
    } else if (mod == "m2") {
      xv <- df$Skor_Fisik
      yv <- round((df$Total_1 - df$Skor_Fisik) / 10 * 100, 1)
      xl <- tr("Skor Fasilitas Fisik (F1-F5, 0-5)", "Physical Facilities Score (F1-F5, 0-5)")
      yl <- tr("Skor Non-Fisik: Sensorik, Layanan & Info (%)", "Non-Physical Score: Sensory, Service & Info (%)")
    } else if (mod == "m3") {
      xv <- df$Skor_Sensorik
      yv <- round((df$Total_1 - df$Skor_Sensorik) / 12 * 100, 1)
      xl <- tr("Skor Layanan Sensorik (S1-S3, 0-3)", "Sensory Services Score (S1-S3, 0-3)")
      yl <- tr("Skor Non-Sensorik: Fisik, Layanan & Info (%)", "Non-Sensory Score: Physical, Service & Info (%)")
    } else {
      xv <- ifelse(df$Kawasan == "Eropa", 1, 0)
      yv <- df$Total_1
      xl <- tr("Dummy Kawasan (0=Asia, 1=Eropa)", "Region Dummy (0=Asia, 1=Europe)")
      yl <- tr("Total Indikator Terpenuhi (0-15)", "Total Fulfilled Indicators (0-15)")
    }
    fit <- lm(yv ~ xv); s <- summary(fit)
    list(df = df, x = xv, y = yv, xl = xl, yl = yl, fit = fit, s = s, b0 = unname(coef(fit)[1]), b1 = unname(coef(fit)[2]), r2 = s$r.squared, pval = s$coefficients[2, 4])
  })
  
  output$reg_plot_title <- renderUI({ paste(reg_engine()$xl, "\u2192", reg_engine()$yl) })
  
  output$regresi_kpi_cards <- renderUI({
    r <- reg_engine(); p_str <- if (r$pval < 0.0001) format(r$pval, scientific = TRUE, digits = 3) else sprintf("%.5f", r$pval)
    tags$div(class = "kpi-grid",
             tags$div(class = "kpi-tile kpi-teal",  tags$div(class = "kpi-icon", svg_icon("trend_up", 20, "#FFF")), tags$div(tags$div(class = "kpi-num", style = "font-size:1.1rem;", sprintf("Y = %.2f + %.2fX", r$b0, r$b1)), tags$div(class = "kpi-lbl", tr("Persamaan OLS", "OLS Equation")))),
             tags$div(class = "kpi-tile kpi-blue",  tags$div(class = "kpi-icon", svg_icon("target", 20, "#FFF")),   tags$div(tags$div(class = "kpi-num", sprintf("%.1f%%", r$r2 * 100)), tags$div(class = "kpi-lbl", tr("R\u00B2 (Determinasi)", "R\u00B2 (Determination)")))),
             tags$div(class = "kpi-tile kpi-amber", tags$div(class = "kpi-icon", svg_icon("search", 20, "#FFF")),   tags$div(tags$div(class = "kpi-num", style = "font-size:1.15rem;", p_str), tags$div(class = "kpi-lbl", tr("p-value (Uji-t)", "p-value (t-Test)")))),
             tags$div(class = "kpi-tile kpi-rose",  tags$div(class = "kpi-icon", svg_icon("check", 20, "#FFF")),    tags$div(tags$div(class = "kpi-num", style = "font-size:1.1rem;", if (r$pval < 0.05) tr("Tolak H\u2080", "Reject H\u2080") else tr("Gagal Tolak H\u2080", "Fail to Reject H\u2080")), tags$div(class = "kpi-lbl", tr("Signifikan (p < 0.001)", "Significant (p < 0.001)"))))
    )
  })
  
  output$chart_scatter_reg <- renderPlotly({
    r <- reg_engine(); df <- r$df; df$X <- r$x; df$Y <- r$y; df$Pred <- predict(r$fit)
    df$Kaw_Disp <- tr_kawasan(df$Kawasan); df$Neg_Disp <- tr_negara(df$Negara)
    pal <- pal_colors(); ord <- order(df$X)
    col_map <- setNames(c(pal$eropa, pal$asia), c(tr_kawasan("Eropa"), tr_kawasan("Asia")))
    pred_lbl <- tr("Prediksi", "Predicted")
    plot_ly() %>%
      add_trace(x = df$X[ord], y = df$Pred[ord], type = "scatter", mode = "lines", name = tr("Garis Regresi OLS", "OLS Regression Line"), line = list(color = "#0D9488", width = 3), hoverinfo = "none") %>%
      add_trace(data = df, x = ~X, y = ~Y, color = ~Kaw_Disp, colors = col_map,
                type = "scatter", mode = "markers", marker = list(size = 10, opacity = 0.85, line = list(color = "#FFF", width = 1)),
                text = ~paste0("<b>", Destinasi, "</b> (", Neg_Disp, ")<br>X: ", X, " | Y: ", Y, "<br>", pred_lbl, ": ", round(Pred, 2)), hoverinfo = "text") %>%
      layout(xaxis = list(title = r$xl), yaxis = list(title = r$yl), legend = list(orientation = "h", y = -0.2), margin = list(l = 10, r = 10, t = 10, b = 55)) %>%
      plotly_theme()
  })
  
  output$tabel_reg_coef <- renderDT({
    cm <- summary(reg_engine()$fit)$coefficients
    df_t <- data.frame(
      Parameter   = c("Intercept (\u03B2\u2080)", "Slope (\u03B2\u2081)"),
      Estimasi    = sprintf("%.3f", cm[, 1]),
      `Std. Error` = sprintf("%.3f", cm[, 2]),
      `t-Stat`    = sprintf("%.2f", cm[, 3]),
      `p-Value`   = ifelse(cm[, 4] < 0.001, "< 0.001 ***", sprintf("%.4f", cm[, 4])),
      check.names = FALSE
    )
    if (!identical(lang(), "id")) names(df_t)[2] <- "Estimate"
    datatable(
      df_t, rownames = FALSE, class = "stripe hover compact",
      options = list(
        dom = "t", paging = FALSE, ordering = FALSE, autoWidth = FALSE, scrollX = TRUE,
        columnDefs = list(
          list(className = "dt-left", targets = 0),
          list(className = "dt-right", targets = 1:3),
          list(className = "dt-center", targets = 4)
        )
      )
    )
  })
  
  # ============================================================================
  # VIEW 5: KATALOG DESTINASI
  # ============================================================================
  
  view_katalog <- function() {
    sel_neg <- isolate(katalog_init_neg())
    reg_choices <- setNames(c("all", "Eropa", "Asia"), c(tr("Semua Kawasan", "All Regions"), tr("Eropa (40)", "Europe (40)"), tr("Asia (40)", "Asia (40)")))
    neg_choices <- setNames(c("all", negara_list), c(tr("Semua Negara", "All Countries"), tr_negara(negara_list)))
    tagList(
      tags$div(class = "featured-card", style = "margin-bottom:1.25rem;",
               tags$div(style = "display:flex; flex-wrap:wrap; gap:0.75rem; align-items:center; justify-content:space-between;",
                        textInput("search_dest_kat", NULL, placeholder = if (lang() == "id") "Filter destinasi atau kota..." else "Filter destination or city...", width = "18rem"),
                        tags$div(class = "kat-filter-group", style = "display:flex; flex-wrap:wrap; gap:0.65rem;",
                                 selectInput("filter_kat_reg", NULL, choices = reg_choices, selected = "all", width = "11rem", selectize = FALSE),
                                 selectInput("filter_kat_neg", NULL, choices = neg_choices, selected = sel_neg, width = "12rem", selectize = FALSE)
                        )
               )
      ),
      tags$div(class = "ah-kat-stage", style = "position:relative; min-height:22rem; border-radius:1.35rem; overflow:hidden;",
               withSpinner(uiOutput("katalog_grid_ui"), color = "#2B4C7E", type = 6)
      )
    )
  }
  
  output$katalog_grid_ui <- renderUI({
    df <- data_utama
    cur_reg <- if (isTRUE(katalog_override())) "all" else (input$filter_kat_reg %||% "all")
    cur_neg <- if (isTRUE(katalog_override())) katalog_init_neg() else (input$filter_kat_neg %||% katalog_init_neg())
    if (!is.null(cur_reg) && cur_reg != "all") df <- filter(df, Kawasan == cur_reg)
    if (!is.null(cur_neg) && cur_neg != "all") df <- filter(df, Negara == cur_neg)
    if (!is.null(input$search_dest_kat) && nzchar(trimws(input$search_dest_kat))) {
      q <- tolower(trimws(input$search_dest_kat)); df <- filter(df, grepl(q, tolower(Destinasi)) | grepl(q, tolower(Kota)))
    }
    
    cards <- lapply(seq_len(nrow(df)), function(i) {
      r <- df[i, ]; grad <- country_theme_gradients[[r$Negara]] %||% "linear-gradient(135deg, #212A2B, #0D9488)"
      if (r$Is_BT) {
        score_pill <- tags$span(style = "background:rgba(255,255,255,0.22); color:#FFF; padding:0.18rem 0.55rem; border-radius:99px; font-size:0.7rem; font-weight:800;", "BT \u00B7 Forbidden")
        prog_bar <- tags$div(style = "font-size:0.76rem; color:var(--text-muted); font-style:italic; margin:0.65rem 0;", tr("Website tidak dapat diakses (HTTP 403)", "Website inaccessible (HTTP 403)"))
      } else {
        score_pill <- tags$span(style = "background:rgba(255,255,255,0.24); color:#FFF; padding:0.18rem 0.6rem; border-radius:99px; font-size:0.74rem; font-weight:800;", paste0(round(r$Persen, 1), "%"))
        dim_keys <- if (identical(lang(), "id")) c("F", "S", "L", "T", "I") else c("P", "S", "Sv", "Tr", "W")
        prog_bar <- tags$div(class = "inner-soft-box", style = "padding:0.65rem 0.75rem;",
          tags$div(class = "dim-bars", style = "margin-top:0;",
            lapply(list(c(dim_keys[1], r$Persen_Fisik, "#4338CA"), c(dim_keys[2], r$Persen_Sensorik, "#6366F1"), c(dim_keys[3], r$Persen_Layanan, "#0284C7"), c(dim_keys[4], r$Persen_Transportasi, "#EA580C"), c(dim_keys[5], r$Persen_Informasi, "#D97706")), function(x) {
              tags$div(tags$div(class = "dim-track", tags$div(class = "dim-fill", style = sprintf("width:%s%%; background:%s;", x[2], x[3]))),
                       tags$div(class = "dim-lbl", x[1], tags$b(paste0(round(as.numeric(x[2])), "%"))))
            })
          )
        )
      }
      tags$div(class = "dest-grid-card",
               tags$div(class = "dest-card-banner", style = paste0("background:", grad, ";"),
                        tags$span(style = "font-size:0.74rem; font-weight:800; display:inline-flex; align-items:center; gap:0.4rem;", HTML(svg_flag_badge(r$Negara)), tr_negara(r$Negara), "\u00B7", r$Kota),
                        score_pill
               ),
               tags$div(class = "dest-card-body",
                        tags$div(tags$div(style = "font-size:1rem; font-weight:800; line-height:1.25; margin-bottom:0.25rem;", r$Destinasi),
                                 tags$div(style = "font-size:0.74rem; color:var(--text-muted); margin-bottom:0.55rem;", tr_kat(r$Kategori_Wisata)), prog_bar),
                        tags$button(class = "btn-open-detail", onclick = sprintf("Shiny.setInputValue('open_dest_modal', '%s', {priority:'event'})", gsub("'", "\\\\'", r$Destinasi)),
                                    svg_icon("search", 14), if (lang() == "id") "Lihat Bukti & Sumber" else "View Evidence & Source")
               )
      )
    })
    tags$div(class = "catalog-grid", cards)
  })
  
  selected_modal_dest <- reactiveVal(NULL)
  observeEvent(input$open_dest_modal, {
    dname <- input$open_dest_modal; selected_modal_dest(dname); r <- filter(data_utama, Destinasi == dname)[1, ]
    showModal(modalDialog(
      title = tags$div(style = "font-weight:800; display:flex; align-items:center; gap:0.5rem;", HTML(svg_flag_badge(r$Negara)), paste(r$Destinasi, "-", r$Kota, paste0("(", tr_negara(r$Negara), ")"))),
      size = "l", easyClose = TRUE,
      tags$div(
        tags$div(style = "display:flex; flex-wrap:wrap; justify-content:space-between; align-items:center; gap:0.5rem; margin-bottom:1rem;",
                 tags$a(href = r$URL, target = "_blank", style = "font-weight:700; color:#0D9488;", paste(tr("Website Resmi:", "Official Website:"), r$URL)),
                 tags$button(class = "btn-open-detail", style = "width:auto; margin:0;", onclick = "requestTranslatedTTS('modal')", svg_icon("speaker", 14), if (lang() == "id") "Bacakan Profil (TTS)" else "Read Profile (TTS)")
        ),
        tags$div(class = "hscroll", withSpinner(DTOutput("modal_bukti_dt"), color = "#2B4C7E", type = 6))
      ),
      footer = modalButton(if (lang() == "id") "Tutup" else "Close")
    ))
  })
  
  output$modal_bukti_dt <- renderDT({
    req(selected_modal_dest())
    ev <- filter(data_bukti, Destinasi == selected_modal_dest()) %>% select(Kode, Indikator, Hasil, Keterangan, URL_Sumber)
    if (!identical(lang(), "id")) {
      mapped_ind <- unname(ind_labels_en[ev$Kode])
      ev$Indikator <- ifelse(!is.na(mapped_ind), mapped_ind, ev$Indikator)
      ev$Hasil <- gsub("Tidak Tersedia", "Unavailable", gsub("Tersedia", "Available", ev$Hasil))
    }
    src_lbl <- tr("Buka Sumber \u2197", "Open Source \u2197")
    ev$URL_Sumber <- ifelse(grepl("^http", ev$URL_Sumber), sprintf("<a href='%s' target='_blank' style='color:#0D9488;font-weight:700;'>%s</a>", ev$URL_Sumber, src_lbl), ev$URL_Sumber)
    if (!identical(lang(), "id")) names(ev) <- c("Code", "Indicator", "Result", "Notes", "Source")
    datatable(
      ev, escape = FALSE, rownames = FALSE, class = "stripe compact",
      options = list(
        pageLength = 15, dom = "t", paging = FALSE, autoWidth = FALSE, scrollX = TRUE,
        columnDefs = list(
          list(width = "48px", targets = 0),
          list(width = "145px", targets = 1),
          list(width = "50px", className = "dt-center", targets = 2),
          list(width = "105px", targets = 4)
        )
      )
    )
  })
  
  # ============================================================================
  # VIEW 6: METODOLOGI PENELITIAN
  # ============================================================================
  
  view_metode <- function() {
    eropa_r <- data_kawasan$Persen_Rata[data_kawasan$Kawasan == "Eropa"]
    asia_r  <- data_kawasan$Persen_Rata[data_kawasan$Kawasan == "Asia"]
    gap_r   <- round(eropa_r - asia_r, 1)
    indo_r  <- data_negara$Persen_Total[data_negara$Negara == "Indonesia"]
    tagList(
      # JUDUL ANALISIS MASALAH KAMI
      tags$div(class = "featured-card card-cool-petrol", style = "margin-bottom:1.25rem;",
               tags$div(style = "display:flex; flex-wrap:wrap; justify-content:space-between; align-items:center; gap:0.85rem;",
                        tags$div(style = "flex:1; min-width:16rem;",
                                 tags$div(style = "font-size:0.72rem; font-weight:800; letter-spacing:0.08em; color:#2B4C7E; text-transform:uppercase; margin-bottom:0.35rem;", tr("Judul Analisis Masalah", "Research Problem Title")),
                                 tags$div(style = "font-size:1.22rem; font-weight:800; line-height:1.35; color:var(--text-main);",
                                          tr("Analisis Kesenjangan Informasi Aksesibilitas Wisata bagi Penyandang Disabilitas pada Website Resmi Destinasi Wisata di Kawasan Asia dan Eropa",
                                             "Tourism Accessibility Information Disparity Analysis for Persons with Disabilities on Official Destination Websites in Asia and Europe"))
                        ),
                        tags$div(class = "spotlight-circle-badge", svg_icon("book", 22, "#1E293B"))
               )
      ),

      tags$div(class = "split sp-7-5",
               tags$div(class = "featured-card",
                        tags$div(style = "font-size:1.12rem; font-weight:800; margin-bottom:0.65rem; display:flex; align-items:center; gap:0.5rem;", svg_icon("book", 20, "#2B4C7E"), tr("Latar Belakang Masalah & Penjelasan", "Background & Problem Explanation")),
                        tags$p(style = "font-size:0.86rem; line-height:1.72; color:var(--text-muted); margin-bottom:0.65rem;",
                               tags$strong(tr("1. Urgensi Informasi Pra-Kunjungan:", "1. Urgency of Pre-Visit Information:")),
                               tr(" Wisatawan penyandang disabilitas memerlukan kepastian ketersediaan fasilitas (jalur ramp, toilet aksesibel, pemandu audio, bahasa isyarat, dan kontak bantuan) di website resmi destinasi ",
                                  " Travelers with disabilities require reliable details on facility availability (ramps, accessible restrooms, audio guides, sign language, and assistance contact) on official destination websites "),
                               tags$strong(tr("sebelum", "before")),
                               tr(" merencanakan perjalanan.", " planning their visit.")),
                        tags$p(style = "font-size:0.86rem; line-height:1.72; color:var(--text-muted); margin-bottom:0.65rem;",
                               tags$strong(tr("2. Permasalahan Kesenjangan Global (UN CRPD Pasal 9):", "2. Global Disparity Problem (UN CRPD Article 9):")),
                               tr(" Walaupun Konvensi Hak Penyandang Disabilitas PBB Pasal 9 menjamin kesetaraan akses fisik dan informasi publik, hasil audit menunjukkan ketimpangan tajam antara destinasi wisata di ",
                                  " Although Article 9 of the UN Convention on the Rights of Persons with Disabilities mandates equal access to physical venues and public information, audit results reveal sharp disparity between "),
                               tags$strong(paste0(tr("Eropa", "Europe"), " (", eropa_r, "%)")), tr(" dan ", " and "),
                               tags$strong(paste0("Asia (", asia_r, "%)")), tr(" dengan gap sebesar ", " with a gap of "),
                               tags$strong(paste0("+", gap_r, "%")),
                               tr(". Bahkan informasi sensorik di Asia rata-rata sangat rendah dan Indonesia baru mencapai ", ". In particular, sensory accessibility disclosure in Asia remains critically low while Indonesia stands at only "),
                               tags$strong(paste0(indo_r, "%")), "."),
                        tags$p(style = "font-size:0.86rem; line-height:1.72; color:var(--text-muted);",
                               tags$strong(tr("3. Fokus Penelitian:", "3. Research Focus:")),
                               tr(" Mengaudit 80 website resmi di 8 negara menggunakan 15 indikator terukur pada 5 dimensi aksesibilitas serta menguji pengaruh keterbukaan kanal digital terhadap kesiapan destinasi.",
                                  " Auditing 80 official websites across 8 countries using 15 measurable indicators across 5 accessibility dimensions and testing how digital channel openness drives overall destination readiness.")),
                        tags$hr(style = "border-color:var(--border-subtle); margin:1rem 0;"),
                        tags$div(style = "font-size:0.95rem; font-weight:800; margin-bottom:0.65rem;", tr("Rincian 15 Indikator pada 5 Dimensi:", "Breakdown of 15 Indicators Across 5 Dimensions:")),
                        tags$div(style = "display:grid; grid-template-columns:repeat(auto-fit, minmax(min(100%, 13rem), 1fr)); gap:0.85rem; font-size:0.82rem; color:var(--text-muted);",
                                 tags$div(tags$div(style = "font-weight:800; color:#2B4C7E;", tr("Fisik (F1-F5)", "Physical (F1-F5)")), tr("F1 Jalur ramp, F2 Toilet aksesibel, F3 Lift, F4 Parkir khusus, F5 Pintu masuk", "F1 Ramps, F2 Accessible restrooms, F3 Elevators, F4 Disabled parking, F5 Accessible entrance")),
                                 tags$div(tags$div(style = "font-weight:800; color:#6366F1;", tr("Sensorik (S1-S3)", "Sensory (S1-S3)")), tr("S1 Bahasa isyarat, S2 Audio deskripsi, S3 Taktil & Braille", "S1 Sign language, S2 Audio description, S3 Tactile & Braille")),
                                 tags$div(tags$div(style = "font-weight:800; color:#0284C7;", tr("Layanan (L1-L2)", "Service (L1-L2)")), tr("L1 Staf pendamping, L2 Peminjaman kursi roda", "L1 Staff assistance, L2 Wheelchair loan")),
                                 tags$div(tags$div(style = "font-weight:800; color:#C8523B;", tr("Transportasi & Digital (T1, I1-I4)", "Transport & Digital (T1, I1-I4)")), tr("T1 Transportasi, I1 Halaman khusus, I2 Kemudahan navigasi, I3 Kelengkapan, I4 Kontak bantuan", "T1 Transport, I1 Dedicated page, I2 Ease of navigation, I3 Completeness, I4 Support contact"))
                        )
               ),
               tags$div(class = "featured-card",
                        tags$div(style = "font-size:1.1rem; font-weight:800; margin-bottom:0.65rem; display:flex; align-items:center; gap:0.5rem;", svg_icon("shield", 20, "#2B4C7E"), tr("Protokol Skoring & Status BT", "Scoring Protocol & BT Handling")),
                        tags$ul(style = "font-size:0.84rem; line-height:1.85; padding-left:1.15rem; color:var(--text-muted);",
                                tags$li(tags$strong(tr("Sampel Data:", "Data Sample:")), tr(" 80 Destinasi (40 Eropa, 40 Asia) dari 8 Negara.", " 80 Destinations (40 Europe, 40 Asia) across 8 Countries.")),
                                tags$li(tags$strong(tr("Total Observasi:", "Total Observations:")), tr(" 80 x 15 indikator = 1.200 pengujian manual + verifikasi URL.", " 80 x 15 indicators = 1,200 manual checks + URL verification.")),
                                tags$li(tags$strong(tr("Skoring Biner:", "Binary Scoring:")), tr(" 1 = ditemukan di website resmi; 0 = tidak ditemukan.", " 1 = published on official website; 0 = not found.")),
                                tags$li(tags$strong(tr("Penanganan Status BT:", "BT Status Rule:")), tr(" 1 destinasi (Mus\u00E9e d'Orsay, Prancis) berstatus BT (HTTP 403 Forbidden), dieksklusi dari rata-rata & regresi (N = 79 Valid).", " 1 destination (Mus\u00E9e d'Orsay, France) is marked BT (HTTP 403 Forbidden) and excluded from averages & regression (N = 79 Valid)."))
                        ),
                        tags$hr(style = "border-color:var(--border-subtle); margin:1rem 0;"),
                        tags$div(style = "font-size:0.95rem; font-weight:800; margin-bottom:0.45rem;", tr("Kurva Perbandingan Skor per Negara", "Cross-Country Score Comparison Curve")),
                        tags$div(style = "font-size:0.75rem; color:var(--text-muted); margin-bottom:0.55rem;", tr("Memvisualisasikan penurunan bertahap skor dari Eropa ke Asia", "Visualizing the step-down gradient from European to Asian scores")),
                        tags$div(class = "inner-soft-box",
                                 withSpinner(plotlyOutput("chart_metode_comparison_curve", height = "15.5rem"), color = "#2B4C7E", type = 6)
                        )
               )
      )
    )
  }

  output$chart_metode_comparison_curve <- renderPlotly({
    df <- data_negara %>% arrange(desc(Persen_Total)) %>% mutate(Negara_Disp = tr_negara(Negara), Kaw_Disp = tr_kawasan(Kawasan))
    pal <- pal_colors()
    cols <- ifelse(df$Kawasan == "Eropa", pal$eropa, pal$asia)
    scr_lbl <- tr("Skor", "Score")
    plot_ly(df, x = ~factor(Negara_Disp, levels = Negara_Disp), y = ~Persen_Total, type = "scatter", mode = "lines+markers",
            line = list(color = "#2B4C7E", width = 3, shape = "spline"),
            fill = "tozeroy", fillcolor = "rgba(43, 76, 126, 0.12)",
            marker = list(size = 10, color = cols, line = list(color = "#FFFFFF", width = 2)),
            text = ~paste0("<b>", Negara_Disp, "</b> (", Kaw_Disp, ")<br>", scr_lbl, ": ", Persen_Total, "%"), hoverinfo = "text") %>%
      layout(xaxis = list(title = "", tickangle = -25, tickfont = list(size = 10)),
             yaxis = list(title = tr("Skor (%)", "Score (%)"), range = c(0, 95)),
             margin = list(l = 10, r = 10, t = 10, b = 55)) %>%
      plotly_theme()
  })

  # ============================================================================
  # VIEW 7: PELUANG USAHA BERBASIS AKAR MASALAH DATA (S1, T1, S3 & OPTIMASI WEB)
  # ============================================================================

  view_bisnis <- function() {
    n_valid <- nrow(data_valid)
    miss_s1 <- sum(is.na(data_valid$S1) | data_valid$S1 == 0)
    miss_t1 <- sum(is.na(data_valid$T1) | data_valid$T1 == 0)
    miss_s3 <- sum(is.na(data_valid$S3) | data_valid$S3 == 0)
    low_cnt <- sum(data_valid$Persen < 50, na.rm = TRUE)

    kpi_biz <- function(cls, ic, val, lbl) {
      tags$div(class = paste("kpi-tile", cls),
               tags$div(class = "kpi-icon", svg_icon(ic, 20, "#FFFFFF")),
               tags$div(tags$div(class = "kpi-num", val), tags$div(class = "kpi-lbl", lbl)))
    }

    opp_card <- function(badge_txt, badge_bg, badge_fg, title_txt, problem_txt, solution_txt, target_txt, action_el = NULL, extra_cls = "") {
      tags$div(class = paste("featured-card", extra_cls), style = "display:flex; flex-direction:column; justify-content:space-between; gap:0.75rem;",
               tags$div(
                 tags$div(style = "display:flex; justify-content:space-between; align-items:center; gap:0.5rem; margin-bottom:0.45rem; flex-wrap:wrap;",
                          tags$span(style = sprintf("background:%s; color:%s; font-size:0.68rem; font-weight:800; padding:0.2rem 0.6rem; border-radius:99px;", badge_bg, badge_fg), badge_txt)
                 ),
                 tags$div(style = "font-size:1.05rem; font-weight:800; color:var(--text-main); margin-bottom:0.55rem; line-height:1.3;", title_txt),
                 tags$div(class = "inner-soft-box", style = "display:flex; flex-direction:column; gap:0.45rem; font-size:0.8rem; line-height:1.58;",
                          tags$div(tags$strong(style = "color:#C8523B;", tr("Akar Masalah: ", "Root Problem: ")), problem_txt),
                          tags$div(tags$strong(style = "color:#0D9488;", tr("Solusi Usaha: ", "Business Solution: ")), solution_txt),
                          tags$div(tags$strong(style = "color:#2B4C7E;", tr("Target & Skema: ", "Target & Model: ")), target_txt)
                 )
               ),
               action_el
      )
    }

    tagList(
      # ROW 1: 4 KPI PELUANG PASAR NYATA DARI 79 DESTINASI VALID
      tags$div(class = "kpi-grid",
               kpi_biz("kpi-rose",  "sliders", paste0(miss_s1, " / ", n_valid), tr("Belum Ada S1 Bahasa Isyarat (67,1%)", "Missing S1 Sign Language (67.1%)")),
               kpi_biz("kpi-amber", "compass", paste0(miss_t1, " / ", n_valid), tr("Belum Ada T1 Transportasi (64,6%)", "Missing T1 Transport Info (64.6%)")),
               kpi_biz("kpi-blue",  "book",    paste0(miss_s3, " / ", n_valid), tr("Belum Ada S3 Taktil/Braille (59,5%)", "Missing S3 Tactile/Braille (59.5%)")),
               kpi_biz("kpi-teal",  "target",  paste0(low_cnt, " ", tr("Destinasi", "Sites")), tr("Skor < 50% (Target Optimasi Web)", "Score < 50% (Web Optimization Target)"))
      ),

      tags$div(style = "margin-top:1.15rem;"),

      # ROW 2: BANNER KONEKSI DATA -> SOLUSI BISNIS
      tags$div(class = "featured-card card-cool-petrol",
               tags$div(style = "font-size:0.72rem; font-weight:800; letter-spacing:0.08em; color:#2B4C7E; text-transform:uppercase; margin-bottom:0.3rem;",
                        tr("Dari Akar Masalah Data ke Solusi Nyata", "From Root-Cause Data to Venture Opportunities")),
               tags$div(style = "font-size:1.14rem; font-weight:800; line-height:1.35; margin-bottom:0.35rem;",
                        tr("4 Rekomendasi Peluang Usaha Mengatasi Krisis Sensorik (S1, S3), Transportasi (T1) & Keterbukaan Web",
                           "4 Recommended Business Models Solving Sensory (S1, S3), Transport (T1) & Web Disclosure Gaps")),
               tags$p(style = "font-size:0.82rem; color:var(--text-muted); margin:0; line-height:1.6;",
                      tr("Temuan Heatmap menunjukkan 3 indikator paling krisis adalah Bahasa Isyarat S1 (32,9%), Transportasi Aksesibel T1 (35,4%), dan Taktil/Braille S3 (40,5%), ditambah Regresi Model 1 yang membuktikan pengaruh kuat kelengkapan web (I1\u2013I4, R\u00B2 = 35,3%). Berikut peluang usaha yang langsung menjawab celah tersebut:",
                         "Heatmap diagnostics show the 3 weakest areas are Sign Language S1 (32.9%), Accessible Transport T1 (35.4%), and Tactile/Braille S3 (40.5%), while OLS Model 1 proves web disclosure drives readiness (R\u00B2 = 35.3%). Below are four ventures directly solving these gaps:"))
      ),

      tags$div(style = "margin-top:1.15rem;"),

      # ROW 3: 4 KARTU PELUANG USAHA REKOMENDASI (GRID 2x2)
      tags$div(class = "split sp-6-6",
               opp_card(
                 tr("PELUANG 1 \u00B7 SOLUSI KRISIS S1 & S3", "OPPORTUNITY 1 \u00B7 S1 & S3 SENSORIAL KIT"),
                 "#FCE7F3", "#BE185D",
                 tr("Jasa Konten Sensorik Siap Pasang (Video Bahasa Isyarat & Audio/Braille Kit)", "Turnkey Sensory Content Kit (Sign-Language Video & Audio/Braille)"),
                 tr("S1 Bahasa Isyarat (32,9%) & S3 Taktil/Braille (40,5%) adalah celah terbesar; di Asia dimensi Sensorik rata-rata baru 14,2%.",
                    "S1 Sign Language (32.9%) & S3 Tactile/Braille (40.5%) are the widest gaps; Asia's sensory average is just 14.2%."),
                 tr("Produksi video pemandu bahasa isyarat 1\u20132 menit siap embed di website resmi, audio guide pra-kunjungan, dan desain peta Braille QR.",
                    "Produce 1-2 min embeddable sign-language guide videos, pre-visit audio guides, and QR-linked tactile/Braille layout templates."),
                 tr("Pengelola museum, taman hiburan & situs budaya (paket produksi B2B sekali bayar atau per pembaruan konten).",
                    "Museums, theme parks & heritage site managers (B2B one-off content kit or periodic update package)."),
                 extra_cls = "card-soft-coral"
               ),
               opp_card(
                 tr("PELUANG 2 \u00B7 SOLUSI KRISIS T1", "OPPORTUNITY 2 \u00B7 ACCESSIBLE MOBILITY"),
                 "#FEF3C7", "#92400E",
                 tr("Kemitraan Direktori & Pemesanan Transportasi Inklusif (T1 Mobility Partner)", "Accessible Transport Directory & Booking Partner (T1 Mobility)"),
                 tr("64,6% website destinasi (T1 hanya 35,4%) tidak menjelaskan cara menjangkau lokasi dengan angkutan ramah kursi roda.",
                    "64.6% of audited websites (T1 only 35.4%) fail to publish wheelchair-accessible transit routes to the venue."),
                 tr("Menyediakan panduan rute aksesibel terkurasi sekaligus menyambungkan wisatawan langsung ke mitra taksi ramah kursi roda, shuttle stasiun/bandara, & sewa kursi roda.",
                    "Curate step-free transit directions connected directly to partner wheelchair taxis, airport/station shuttles & mobility rentals."),
                 tr("Operator transportasi disabilitas & agen travel inklusif (skema komisi referral per pemesanan & featured partner).",
                    "Accessible transport operators & inclusive tour agencies (per-booking referral commission & featured partner placement).")
               )
      ),

      tags$div(style = "margin-top:1.15rem;"),

      tags$div(class = "split sp-6-6",
               opp_card(
                 tr("PELUANG 3 \u00B7 PENGELOLA (FITUR PRO)", "OPPORTUNITY 3 \u00B7 SITE OPTIMIZATION"),
                 "#DCFCE7", "#166534",
                 tr("Paket Laporan Gap & Optimasi Halaman Accessibility (Rp 500 Rb \u2192 Spotlight \u2265 60%)", "Gap Report & Accessibility Web Optimization Package (Rp 500 Rb \u2192 Spotlight \u2265 60%)"),
                 tr("Indonesia baru 12,0% dan puluhan destinasi skornya < 50%, padahal kanal web I1\u2013I4 mendorong skor lain (R\u00B2 = 35,3%).",
                    "Indonesia scores just 12.0% with many venues < 50%, even though digital channels I1\u2013I4 strongly drive overall readiness (R\u00B2 = 35.3%)."),
                 tr("Audit gap 15 indikator + template siap pakai pembuatan halaman Accessibility resmi agar lolos ambang skor \u2265 60% untuk tampil di Sponsored Spotlight.",
                    "15-indicator gap report + ready-to-publish Accessibility page template to reach \u2265 60% and qualify for Sponsored Spotlight."),
                 tr("Pengelola destinasi berskor < 50% yang ingin menaikkan kredibilitas & promosi inklusif secara objektif.",
                    "Destinations scoring < 50% seeking credible compliance gains and verified inclusive promotion."),
                 action_el = tags$button(class = "btn-open-detail", style = "margin-top:0;",
                                         onclick = "Shiny.setInputValue('btn_open_upgrade_modal', Math.random(), {priority:'event'})",
                                         tr("Cek Kelayakan Destinasi (< 50%) di Fitur Pro \u2192", "Check Venue Eligibility (< 50%) in Pro \u2192")),
                 extra_cls = "card-mint-sage"
               ),
               opp_card(
                 tr("PELUANG 4 \u00B7 WISATAWAN (FITUR PRO)", "OPPORTUNITY 4 \u00B7 TRAVELER AUDIT REQUEST"),
                 "#E0F2FE", "#0369A1",
                 tr("Layanan Request Audit 15 Indikator (Wishlist Gratis 3 Minggu & Express 2\u00D724 Jam Rp 75 Rb)", "15-Indicator Audit Request (Free 3-Week Wishlist & 48h Express Rp 75 Rb)"),
                 tr("Wisatawan disabilitas membutuhkan verifikasi website resmi untuk destinasi baru yang belum tercakup dalam 80 sampel awal.",
                    "Travelers with disabilities need official website verification for tourist sites beyond the initial 80 destinations."),
                 tr("Wishlist Gratis (antrean \u00B13 minggu) memperluas katalog secara organik tanpa biaya iklan; Express 2\u00D724 Jam melayani kebutuhan pra-keberangkatan mendesak.",
                    "Free Wishlist (~3-week queue) grows the catalog organically; 48h Express serves urgent pre-trip accessibility verification."),
                 tr("Wisatawan disabilitas, lansia & keluarga dengan stroller (B2C eceran & penggerak pertumbuhan database).",
                    "Disabled travelers, seniors & families with strollers (on-demand B2C & organic catalog growth engine)."),
                 action_el = tags$button(class = "btn-open-detail", style = "margin-top:0;",
                                         onclick = "Shiny.setInputValue('btn_open_upgrade_modal', Math.random(), {priority:'event'})",
                                         tr("Ajukan Request Audit di Fitur Pro \u2192", "Submit Audit Request in Pro \u2192"))
               )
      ),

      tags$div(style = "margin-top:1.15rem;"),

      # ROW 4: BUKTI UKURAN PASAR NYATA DARI DATASET
      tags$div(class = "split sp-7-5",
               tags$div(class = "featured-card",
                        tags$div(style = "font-size:1.05rem; font-weight:800;", tr("Persentase Destinasi yang Belum Terpenuhi per Indikator (Celah Pasar)", "Percentage of Destinations Missing Each Indicator (Market Gap)")),
                        tags$div(style = "font-size:0.78rem; color:var(--text-muted); margin-bottom:0.5rem;", tr("Semakin tinggi batang oranye/merah, semakin besar kebutuhan layanan optimasi & konten di indikator tersebut", "Taller red/amber bars indicate stronger demand for content and optimization services on that indicator")),
                        withSpinner(plotlyOutput("chart_biz_gap_opportunity", height = "19rem"), color = "#C8523B", type = 6)
               ),
               tags$div(class = "featured-card",
                        tags$div(style = "font-size:1.05rem; font-weight:800; margin-bottom:0.35rem;", tr("Destinasi Prioritas Sasaran Peluang Usaha", "Priority Target Destinations from Audit Data")),
                        tags$div(style = "font-size:0.78rem; color:var(--text-muted); margin-bottom:0.65rem;", tr("Contoh destinasi berskor < 50% beserta celah spesifik S1, T1, dan S3 yang bisa digarap", "Sample venues scoring < 50% along with specific S1, T1, and S3 gaps to address")),
                        tags$div(class = "inner-soft-box hscroll", style = "padding:0.6rem;",
                                 withSpinner(DTOutput("tabel_biz_targets"), color = "#2B4C7E", type = 6)
                        )
               )
      )
    )
  }

  output$chart_biz_gap_opportunity <- renderPlotly({
    miss_pct <- sapply(all_indicators, function(col) round(mean(is.na(data_valid[[col]]) | data_valid[[col]] == 0) * 100, 1))
    labs_map <- if (lang() == "id") ind_labels_id else ind_labels_en
    df_gap <- data.frame(Kode = names(miss_pct), Indikator = paste0(names(miss_pct), " \u00B7 ", unname(labs_map[names(miss_pct)])), Gap = unname(miss_pct), stringsAsFactors = FALSE) %>%
      arrange(Gap)
    cols <- ifelse(df_gap$Gap >= 58, "#C8523B", ifelse(df_gap$Gap >= 40, "#F59E0B", "#2B4C7E"))
    plot_ly(df_gap, x = ~Gap, y = ~factor(Indikator, levels = Indikator), type = "bar", orientation = "h",
            marker = list(color = cols), text = ~paste0(Gap, "%"), textposition = "outside") %>%
      layout(xaxis = list(title = tr("% Destinasi Belum Terpenuhi", "% Destinations Missing"), range = c(0, 82)),
             yaxis = list(title = "", tickfont = list(size = 10)),
             margin = list(l = 10, r = 36, t = 10, b = 35)) %>%
      plotly_theme()
  })

  output$tabel_biz_targets <- renderDT({
    sub <- data_valid %>%
      filter(Persen < 50) %>%
      arrange(Persen) %>%
      mutate(
        Negara_D = tr_negara(Negara),
        Gap_S1 = ifelse(is.na(S1) | S1 == 0, tr("Belum", "Missing"), tr("Ada", "Yes")),
        Gap_T1 = ifelse(is.na(T1) | T1 == 0, tr("Belum", "Missing"), tr("Ada", "Yes")),
        Gap_S3 = ifelse(is.na(S3) | S3 == 0, tr("Belum", "Missing"), tr("Ada", "Yes")),
        Skor_P = paste0(round(Persen, 1), "%")
      ) %>%
      select(Destinasi, Negara_D, Skor_P, Gap_S1, Gap_T1, Gap_S3)
    names(sub) <- if (identical(lang(), "id")) {
      c("Destinasi", "Negara", "Skor", "S1 Isyarat", "T1 Transp.", "S3 Braille")
    } else {
      c("Destination", "Country", "Score", "S1 Sign", "T1 Transit", "S3 Braille")
    }
    datatable(sub, rownames = FALSE, class = "stripe hover compact",
              options = list(pageLength = 6, dom = "tp", ordering = FALSE, autoWidth = FALSE, scrollX = TRUE))
  })
  
}

shinyApp(ui = ui, server = server)
