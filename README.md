# simama
SIMAMA (Smart Maternal Risk Mapping) adalah sebuah sistem berbasis data yang dirancang untuk memetakan risiko kesehatan maternal di Indonesia secara presisi. Proyek ini menggunakan analisis statistik multivariat dan spasial untuk mengidentifikasi wilayah prioritas intervensi guna mendukung percepatan penurunan Angka Kematian Ibu sesuai target SDGs.

# - Input Packages
packages_needed <- c(
  "tidyverse", "janitor", "skimr", "corrplot",
  "factoextra", "cluster", "broom", "scales",
  "ggrepel", "patchwork", "knitr", "kableExtra",
  "RColorBrewer"
)
new_packages <- packages_needed[!(packages_needed %in% installed.packages()[,"Package"])]
if (length(new_packages)) install.packages(new_packages, dependencies = TRUE)
invisible(lapply(packages_needed, library, character.only = TRUE))

# - Input Data Utama
utama <- readxl::read_excel(
  "C:/Users/mhadr/OneDrive - UNIVERSITAS INDONESIA/LOMBA/Data Utama_Rev.xlsx",
  col_names = FALSE
)
colnames(utama) <- c(
  "provinsi",
  "nonfaskes_pct"
)
utama <- utama[-nrow(utama), ]

# - Input Data Kemiskinan
poverty <- readxl::read_excel(
  "C:/Users/mhadr/OneDrive - UNIVERSITAS INDONESIA/LOMBA/Poverty_Rev.xlsx",
  col_names = FALSE
)
head(poverty)

# - Input Data JKN
jkn <- readxl::read_excel(
  "C:/Users/mhadr/OneDrive - UNIVERSITAS INDONESIA/LOMBA/JKN.xlsx",
  col_names = FALSE
)
head(jkn)
jkn <- jkn[-nrow(jkn), ]

# - Input Data Nakes
nakes <- readxl::read_excel(
  "C:/Users/mhadr/OneDrive - UNIVERSITAS INDONESIA/LOMBA/Nakes_Rev.xlsx",
  col_names = TRUE
)
nakes <- nakes[-nrow(nakes), ]

# - Input Data Faskes 
faskes <- readxl::read_excel(
  "C:/Users/mhadr/OneDrive - UNIVERSITAS INDONESIA/LOMBA/Faskes_Rev.xlsx",
  col_names = TRUE
)
faskes <- faskes[-nrow(faskes), ]  

# - Konstruksi Variabel Faskes
# Dimasukkan: RS, Puskesmas, Pustu, Klinik Utama, Klinik Pratama
# Dibuang: Apotek, Balai Kesehatan (tidak punya fungsi persalinan)

faskes <- faskes %>%
  mutate(
    total_faskes = Sarana_Kesehatan +
      `Desa/Kelurahan Yang Memiliki Sarana Kesehatan - Puskesmas` +
      `Desa/Kelurahan Yang Memiliki Sarana Kesehatan - Puskesmas Pembantu` +
      `Desa/Kelurahan Yang Memiliki Sarana Kesehatan - Klinik Utama (Unit)` +
      `Desa/Kelurahan Yang Memiliki Sarana Kesehatan - Klinik Pratama`
  ) %>%
  select(Wilayah, total_faskes) %>%
  rename(provinsi = Wilayah)

  # - Konstruksi Variabel Nakes
# Dimasukkan (relevan maternal, equal weight):
#   Midwife       → tulang punggung pertolongan persalinan
#   Public Health → ANC dan promosi kesehatan ibu
#   Nutritionist  → gizi ibu hamil dan pasca persalinan
#   Medical Workers → dokter umum/spesialis di faskes
#
# Dibuang beserta justifikasi:
#   Pharmaceutical         → dispensing obat, bukan obstetri
#   Environmental Health   → sanitasi lingkungan
#   Clinical Psychology    → kesehatan jiwa, bukan persalinan
#   Physical Therapist     → rehabilitasi
#   Medical Technician     → penunjang lab/radiologi
#   Biomedical Engineer    → alat kesehatan, bukan klinis
#   Traditional Health     → tidak terstandarisasi Kemenkes

  nakes <- nakes %>%
  mutate(
    total_nakes = `Number of Midwife` +
                  `Number of Public Health Worker` +
                  `Number of Nutritionist` +
                  `Number of Medical Workers`
  ) %>%
  select(Wilayah, total_nakes) %>%
  rename(provinsi = Wilayah)

  # - Merge Tabel
  df <- utama %>%
  left_join(faskes,      by = "provinsi") %>%
  left_join(nakes,       by = "provinsi") %>%
  left_join(jkn,      by = "provinsi") %>%
  left_join(poverty,  by = "provinsi")