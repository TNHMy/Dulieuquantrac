## Thực hành 3 phần C
# Gọi các thư viện cần thiết
library(tidyverse)
library(readxl)
library(readr)
library(ggplot2)
library(dplyr)
library(tidyr)
# Đọc dữ liệu file csv
data <- read_csv("F:/Khai phá dữ liệu/BAITHUCHANH/TH2/TH2_Output/TH2_FullData_22166054.csv ")
# Lọc dữ liệu
data_filtered <- data %>%
  group_by(Year, Month) %>%
  filter(sum(!is.na(runoff)) > 0) %>%
  ungroup()
# Tính giá trị trung bình theo từng tháng
tb_month <- data_filtered %>%
  group_by(Year, Month) %>%
  summarise(Trung_Binh_DongChay = mean(runoff, na.rm = TRUE))
tb_month$Month <- factor(tb_month$Month, levels = c(4:12, 1:3))
tb_month <- tb_month %>% arrange(Year, Month)
write_csv(tb_month, "F:/Khai phá dữ liệu/BAITHUCHANH/TH3/TB_B1_22166054.csv")
# Tính toán tổng thể
tt_group <- data_filtered %>%
  group_by(Month) %>%
  summarise(
    Mean = mean(runoff, na.rm = TRUE),
    Median = median(runoff, na.rm = TRUE),
    Range = max(runoff, na.rm = TRUE) - min(runoff, na.rm = TRUE))
write_csv(tt_group, "F:/Khai phá dữ liệu/BAITHUCHANH/TH3/TT_B2_22166054.csv")

# Vẽ boxplot
data_box <- data_filtered %>%
  filter(!is.na(runoff)) %>%
  group_by(Month)
data_box$Month <- factor(data_box$Month, levels = 1:12, labels = c("Jan", "Feb", "Mar", "Apr", "May", "Jun",
                                                        "Jul", "Aug", "Sep", "Oct", "Nov", "Dec"))
ggplot(data = data_box, aes(x = Month, y = runoff)) +
  geom_boxplot(fill = "blue", color = "yellow", outlier.colour = "red") +
  labs(
    title = "CHU KÌ BIẾN ĐỘNG DÒNG CHẢY THEO THÁNG",
    x = "Tháng",
    y = "Dòng chảy trung bình tháng (m³/s)"
  ) +
  theme(
    plot.title = element_text(hjust = 0.5)
  )



