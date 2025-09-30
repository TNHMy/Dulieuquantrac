# Gọi thư viện
library(readxl)
library(readr)
library(dplyr)
library(ggplot2)

# Đọc file
nino <- read_excel("F:/Khai phá dữ liệu/BAITHUCHANH/TH4/nino34_long.xlsx")
tb_b1 <- read_csv("F:/Khai phá dữ liệu/BAITHUCHANH/TH3/TB_B1_22166054.csv")
th2 <- read_csv("F:/Khai phá dữ liệu/BAITHUCHANH/TH2/TH2_Output/TH2_FullData_22166054.csv")

# XỬ LÝ DỮ LIỆU:
tb_b1 <- tb_b1 %>%
  mutate(Time_decimal = Year + (Month - 1) / 12)

# Hồi quy và vẽ dòng chảy trung bình tháng theo thời gian
model <- lm(Trung_Binh_DongChay ~ Time_decimal, data = tb_b1)
summary(model)

ggplot(tb_b1, aes(x = Time_decimal, y = Trung_Binh_DongChay)) +
  geom_point(color = "yellow", alpha = 0.5) +
  geom_smooth(method = "lm", color = "red", se = FALSE) +
  labs(
    title = "Hồi quy giữa Trung_Binh_DongChay và Năm",
    x = "Năm",
    y = "Lưu lượng trung bình tháng"
  ) +
  scale_x_continuous(breaks = seq(1979, max(tb_b1$Year), by = 5)) +
  theme_minimal() +
  theme(plot.title = element_text(hjust = 0.5))

# Tính trung bình các khoảng thời gian
nino_summary <- nino %>%
  rowwise() %>%
  mutate(
    Year_Avg = mean(c_across(Jan:Dec), na.rm = TRUE),
    Jan_Apr_Avg = mean(c_across(Jan:Apr), na.rm = TRUE),
    May_Dec_Avg = mean(c_across(May:Dec), na.rm = TRUE)
  ) %>%
  ungroup() %>%
  select(YEAR, Year_Avg, Jan_Apr_Avg, May_Dec_Avg)
## 
flow_summary <- th2 %>%
  group_by(Year) %>%
  summarise(
    Year_Avg = mean(runoff, na.rm = TRUE),
    Jan_Apr_Avg = mean(runoff[Month >= 1 & Month <= 4], na.rm = TRUE),
    May_Dec_Avg = mean(runoff[Month >= 5 & Month <= 12], na.rm = TRUE),
    .groups = "drop"
  )
# Kết hợp theo năm
combined <- left_join(flow_summary, nino_summary, by = c("Year" = "YEAR"))

# Lọc khoảng thời gian hợp lý
data_filtered <- combined %>%
  filter(Year >= 1979 & Year <= 2018)
# Vẽ hồi quy
ggplot(data_filtered, aes(x = Year_Avg.y, y = Year_Avg.x)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "blue") +
  labs(
    title = "Hồi quy trung bình năm (1979-2018)",
    x = "Chỉ số Nino trung bình năm",
    y = "Dòng chảy trung bình năm"
  ) +
  theme_minimal()
# Vẽ hồi quy cho mùa khô
ggplot(data_filtered, aes(x = Jan_Apr_Avg.y, y = Jan_Apr_Avg.x)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "orange") +
  labs(
    title = "Hồi quy mùa khô (1979-2018)",
    x = "Chỉ số Nino trung bình mùa khô",
    y = "Dòng chảy trung bình mùa khô"
  ) +
  theme_minimal()
# Vẽ hồi quy cho mùa mưa
ggplot(data_filtered, aes(x = May_Dec_Avg.y, y = May_Dec_Avg.x)) +
  geom_point() +
  geom_smooth(method = "lm", se = FALSE, color = "darkgreen") +
  labs(
    title = "Hồi quy mùa mưa (1979-2018)",
    x = "Chỉ số Nino trung bình mùa mưa",
    y = "Dòng chảy trung bình mùa mưa"
  ) +
  theme_minimal()
