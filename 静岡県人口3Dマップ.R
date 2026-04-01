pacman::p_load(estatapi,rmapshaper,sf,ggplot2,showtext,tidyverse,rayshader,magick,cowplot)

font_add_google("Dela Gothic One", "dela")
font_add_google("M PLUS 1p", "mplus")
showtext_auto() 


raw_data <- st_read("~/Desktop/Geoファイル/静岡県境界ファイル/N03-20240101_22.shp", options = "ENCODING=UTF-8")

shizuoka_data <- ms_simplify(raw_data, keep = 0.05, keep_shapes = TRUE)
shizuoka_data <- st_transform(shizuoka_data, crs = 4326)

shizuoka_shp <- shizuoka_data %>%
  mutate(
    N03_007 = if_else(str_detect(N03_007, "^2213|^2214"), "22130", N03_007)
  ) %>%
  group_by(N03_007) %>% 
  summarise(
    prefecture = first(N03_001),
    city_name  = first(N03_004),
    sub_name   = first(N03_005), 
    geometry   = st_union(geometry),
    .groups = "drop"
  )

ggplot(data = shizuoka_shp) +
  geom_sf() +
  theme_minimal() +
  labs(title = "国土数値情報の軽量化済みデータ")

#--------------------------------------------

appId <- "a0cd070d1ad1dd8030c1aabdabc50ee32902c254"
data <- estat_getStatsData(appId = appId, statsDataId = "0000020201", cdCat01 = "A2301")

shizuoka_city_stats <- data %>%
  select(area_code, 調査年, value) %>%
  mutate(value = as.numeric(value)) %>%
  # 浜松市の区（22138, 22139, 22140）の行を完全に捨て総数データのみ残す
  filter(!area_code %in% c("22138", "22139", "22140")) %>%
  filter(str_detect(area_code, "^22"), area_code != "22000") %>%
  filter(調査年 %in% c("2023年度", "2013年度")) %>%
  pivot_wider(names_from = 調査年, values_from = value)

shizuoka_final <- shizuoka_shp %>%
  left_join(shizuoka_city_stats, by = c("N03_007" = "area_code")) %>% 
  select(-c(prefecture, N03_007)) %>% 
  mutate(change = round((`2023年度` - `2013年度`) / `2013年度` * 100, 2))

shizuoka_labels_coords <- shizuoka_final %>%
  st_point_on_surface() %>% 
  mutate(
    x = st_coordinates(.)[,1],
    y = st_coordinates(.)[,2]
  )


showtext_auto(FALSE) # showtextを一時停止して標準デバイスで書き出す

p_for_legend <- ggplot(shizuoka_final) +
  geom_sf(aes(fill = change)) +
  scale_fill_gradientn(
    colors = c("#D73027", "#FC8D59", "#F7F7F7", "#91BFDB", "#4575B4"),
    values = scales::rescale(c(-25, -10, 0, 2, 5)), 
    limits = c(-25, 5),
    oob = scales::squish,
    name = "人口増減 (%)"
  ) +  
  theme(
    legend.background = element_rect(fill = "transparent", color = NA),
    legend.key = element_rect(fill = "transparent", color = NA)
  )

legend_only <- get_legend(p_for_legend)
# ggsave("~/Desktop/legend_temp.png", legend_only, width = 2, height = 4, bg = "transparent", device = "png")

# showtextを再開
showtext_auto(TRUE)
font_add_google("M PLUS 1p", "mplus")

# 3Dレンダリング用のベースマップ
p_diff_fixed <- ggplot(data = shizuoka_final) +
  geom_sf(aes(fill = change), color = "white", size = 0.2) +
  geom_text(data = shizuoka_labels_coords, aes(x = x, y = y, label = city_name),
            family = "mplus", size = 3, color = "black") +
  scale_fill_gradientn(
    colors = c("#D73027", "#FC8D59", "#F7F7F7", "#91BFDB", "#4575B4"),
    values = scales::rescale(c(-25, -10, 0, 2, 5)), 
    limits = c(-25, 5),
    oob = scales::squish
  ) +
  theme_void() +
  theme(legend.position = "none", plot.background = element_rect(fill = "white", color = NA))

# 3D実行と撮影
plot_gg(p_diff_fixed, 
        multicore = TRUE, 
        width = 6, 
        height = 6, 
        scale = 300, 
        zoom = 0.6, 
        phi = 40, 
        theta = 0, 
        windowsize = c(1000, 1000),
        shadowcolor = "#222222", 
        sunangle = 225,          
        offset_edges = TRUE,     
        shadow_intensity = 0.2,
)

# 窓が開いていることを確認して実行
# render_snapshot(filename = "~/Desktop/shizuoka_3d_raw.png", clear = TRUE)

if (file.exists("~/Desktop/shizuoka_3d_raw.png") && file.exists("~/Desktop/legend_temp.png")) {
  
  img_map <- image_read("~/Desktop/shizuoka_3d_raw.png") %>% image_trim()
  img_legend <- image_read("~/Desktop/legend_temp.png")
  
  final_image <- image_composite(
    img_map, 
    image_scale(img_legend, "x400"), 
    gravity = "NorthWest", 
    offset = "+50+50"
  )
  
  # image_write(final_image, "~/Desktop/shizuoka_final_perfect.png")
}








