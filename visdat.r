# INSTALL PACKAGE
install.packages("readxl")
install.packages("ggplot2")
install.packages("dplyr")
install.packages("tidyr")


# MEMANGGIL LIBRARY
library(readxl)
library(ggplot2)
library(dplyr)
library(tidyr)

# IMPORT FILE EXCEL
data_mhs <- read_excel("C:/Users/FANISAM/Downloads/mhs_25.xlsx")

# MENGHITUNG JUMLAH
data_grafik <- data_mhs %>%
  group_by(Prodi, JK) %>%
  summarise(Jumlah = n(), .groups = "drop")

# AMBIL 10 PRODI TERBANYAK
top_prodi <- data_grafik %>%
  group_by(Prodi) %>%
  summarise(Total = sum(Jumlah)) %>%
  arrange(desc(Total)) %>%
  slice(1:10)

# FILTER DATA
data_grafik <- data_grafik %>%
  filter(Prodi %in% top_prodi$Prodi)

# MEMBUAT DIAGRAM
ggplot(
  data_grafik,
  aes(
    x = reorder(Prodi, Jumlah),
    y = Jumlah,
    fill = JK
  )
) +
  
  geom_bar(
    stat = "identity",
    position = "dodge"
  ) +
  
  # Angka di ujung batang
  geom_text(
    aes(label = Jumlah),
    position = position_dodge(width = 0.9),
    hjust = -0.2,
    size = 4
  ) +
  
  # Warna
  scale_fill_manual(
    values = c(
      "L" = "green",
      "P" = "pink"
    ),
    
    labels = c(
      "L" = "Laki-laki",
      "P" = "Perempuan"
    )
  ) +
  
  coord_flip() +
  
  labs(
    title = "Jumlah Mahasiswa Laki-laki dan Perempuan per Program Studi",
    x = "Program Studi",
    y = "Jumlah Mahasiswa",
    fill = "Gender"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold",
      size = 14
    )
  )
