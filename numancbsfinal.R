# 1. GEREKL?? PAKETLER??N KURULUMU VE Y??KLENMES??
gerekli_paketler <- c("sf", "dplyr", "ggplot2", "geodata", "viridis")
yeni_paketler <- gerekli_paketler[!(gerekli_paketler %in% installed.packages()[,"Package"])]
if(length(yeni_paketler)) install.packages(yeni_paketler)

library(sf)
library(dplyr)
library(ggplot2)
library(geodata)

# 2. MEKANSAL VER??Y?? (HAR??TA) ??ND??RME
cat("Harita verisi indiriliyor, l??tfen bekleyin...\n")
turkiye_haritasi <- gadm(country = "TUR", level = 1, path = tempdir()) %>% st_as_sf()

# G??neydo??u Anadolu B??lgesi'ndeki t??m illeri filtreliyoruz
hedef_iller <- c("Gaziantep", "Diyarbakir", "Sanliurfa", "Batman", "Adiyaman", "Siirt", "Mardin", "Kilis", "Sirnak")
bolge_haritasi <- turkiye_haritasi %>% filter(NAME_1 %in% hedef_iller)

# 3. YATIRIM VER?? SET??N??N OLU??TURULMASI
# 9 il i??in proje d??ng??s?? y??netimi kapsam??nda g??ncellenmi?? sentetik b??t??e verileri
yatirim_verisi <- data.frame(
  il_adi = c("Gaziantep", "Diyarbakir", "Sanliurfa", "Batman", "Adiyaman", "Siirt", "Mardin", "Kilis", "Sirnak"),
  tamamlanan_proje = c(120, 85, 90, 38, 45, 30, 45, 20, 52),
  toplam_butce_milyon_tl = c(350.4, 210.8, 245.0, 95.0, 110.5, 85.4, 120.5, 45.2, 150.2)
)

# 4. VER?? B??RLE??T??RME (JOIN ????LEM??)
analiz_verisi <- bolge_haritasi %>%
  left_join(yatirim_verisi, by = c("NAME_1" = "il_adi"))

# 5. G??RSELLE??T??RME VE ANAL??Z
proje_haritasi <- ggplot(data = analiz_verisi) +
  geom_sf(aes(fill = toplam_butce_milyon_tl), color = "white", linewidth = 0.8) +
  geom_sf_text(aes(label = NAME_1), size = 3.5, color = "green", fontface = "bold") +
  scale_fill_viridis_c(option = "magma", name = "B??t??e (Milyon TL)", direction = -1) +
  theme_minimal() +
  labs(
    title = "G??neydo??u Anadolu B??lgesel Kalk??nma Yat??r??m Haritas??",
    subtitle = "Proje D??ng??s?? Y??netimi Kapsam??nda ??llere G??re B??t??e Da????l??mlar??",
    caption = "Veri Kayna????: Sentetik Proje Verisi | Proje Y??r??t??c??s??: Cengiz",
    x = "Boylam",
    y = "Enlem"
  ) +
  theme(
    plot.title = element_text(face = "bold", size = 15, hjust = 0.5, color = "#2c3e50"),
    plot.subtitle = element_text(size = 11, hjust = 0.5, color = "#7f8c8d"),
    legend.position = "right"
  )

# Haritay?? ekrana yazd??r
print(proje_haritasi)