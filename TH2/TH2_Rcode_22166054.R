library(readxl)
library(readr)
library(tidyverse)
library(lubridate)

# Đường dẫn file Excel đã làm sạch
fname <- "F:/Khai phá dữ liệu/BAITHUCHANH/TH2/TH2_Input_22166054.xlsx"
# Lấy tên các sheet
allsheets <- excel_sheets(fname)

# Xuất từng sheet ra file CSV
for (i in 1:length(allsheets)) {
  sheet_name <- allsheets[i]
  data <- read_excel(fname, sheet = sheet_name)
  write_csv(data, paste0("F:/Khai phá dữ liệu/BAITHUCHANH/TH2/TH2_Input/", sheet_name, ".csv"))
}


##Bước 3

data_1979 <- read_csv("F:/Khai phá dữ liệu/BAITHUCHANH/TH2/TH2_Input/1979.csv") %>%
  rename(Day = Date)

month_order <- c(4:12, 1:3)
months_with_31_days <- c(1, 3, 5, 7, 8, 10, 12)

data_long <- data_1979 %>%
  pivot_longer(
    cols = -Day,
    names_to = "Month",
    values_to = "runoff"
  ) %>%
  mutate(
    Month_num = match(Month, month.abb),
    Month = factor(Month_num, levels = month_order),
    Year = 1979
  ) %>%
  # Loại các dòng có Day = 31 ở tháng không có 31 ngày
  filter(!(Day == 31 & !Month_num %in% months_with_31_days)) %>%
  # Loại 30/2 nếu có
  filter(!(Month_num == 2 & Day > 28)) %>%
  mutate(
    Date = make_datetime(year = Year, month = Month_num, day = Day, hour = 0, min = 0, sec = 0),
    runoff = as.numeric(runoff)
  ) %>%
  group_by(Month) %>%
  mutate(
    runoff = if_else(is.na(runoff), mean(runoff, na.rm = TRUE), runoff)
  ) %>%
  ungroup() %>%
  arrange(factor(Month, levels = month_order), Day) %>%
  select(Date, Year, Month, Day, runoff)

write_csv(data_long, "F:/Khai phá dữ liệu/BAITHUCHANH/TH2/newdat_1979.csv")


##Bước 4

# Đường dẫn đến thư mục chứa các file đầu vào và đầu ra
input_folder <- "F:/Khai phá dữ liệu/BAITHUCHANH/TH2/TH2_Input/"
output_folder <- "F:/Khai phá dữ liệu/BAITHUCHANH/TH2/TH2_Output/"

# Lấy danh sách các file .csv trong thư mục input
csv_files <- list.files(path = input_folder, pattern = "\\.csv$", full.names = TRUE)

# Khởi tạo tibble rỗng để chứa dữ liệu gộp từ tất cả các năm
allData <- tibble()

# Xác định các tháng có 31 ngày (để loại bỏ các ngày 31 sai)
months_with_31_days <- c(1, 3, 5, 7, 8, 10, 12)

# Thứ tự tháng đặc biệt (ví dụ để biểu diễn năm thủy văn: T4 → T3)
month_order <- c(4:12, 1:3)

# Vòng lặp qua từng file CSV
for (file in csv_files) {
  
  # Trích tên file và lấy năm từ tên file, ví dụ: "1979.csv" → 1979
  filename <- basename(file)
  year <- str_extract(filename, "\\d{4}") %>% as.integer()
  
  # Đọc dữ liệu, đổi tên cột "Date" thành "Day", ép kiểu các tháng về numeric
  raw_data <- read_csv(file, show_col_types = FALSE) %>%
    rename(Day = Date) %>%
    mutate(across(-Day, as.numeric))  # Ép tất cả cột trừ Day sang numeric
  
  # Chuyển từ dạng rộng sang dài, thêm thông tin về tháng và năm
  tempData <- raw_data %>%
    pivot_longer(
      cols = -Day,
      names_to = "Month",          # Tên tháng (dạng chuỗi như "Jan", "Feb", ...)
      values_to = "runoff"         # Giá trị lưu lượng dòng chảy
    ) %>%
    mutate(
      Month_num = match(Month, month.abb),          # Chuyển tên tháng sang số
      Month = factor(Month_num, levels = month_order),  # Giữ thứ tự tháng đặc biệt
      Year = year                                    # Gán năm cho từng dòng
    ) %>%
    # Loại bỏ các dòng có ngày 31 ở tháng không có 31 ngày
    filter(!(Day == 31 & !Month_num %in% months_with_31_days)) %>%
    # Loại bỏ 30/2 và 29/2 nếu không phải năm nhuận
    filter(!(Month_num == 2 & ((Day == 29 & !leap_year(Year)) | Day > 29))) %>%
    # Tạo cột Date ở định dạng datetime: "yyyy-mm-dd 00:00:00"
    mutate(
      Date = as.POSIXct(sprintf("%04d-%02d-%02d 00:00:00", Year, Month_num, Day), 
                        format = "%Y-%m-%d %H:%M:%S", tz = "UTC")) %>%
    # Sắp xếp theo tháng và ngày
    arrange(factor(Month, levels = month_order), Day) %>%
    # Chọn các cột cần thiết
    select(Date, Year, Month, Day, runoff)
  
  # Ghi kết quả của năm hiện tại ra file riêng
  output_file <- paste0(output_folder, "newdat_", year, ".csv")
  write_csv(tempData, output_file)
  
  # Gộp vào dữ liệu tổng hợp
  allData <- bind_rows(allData, tempData)
}

# Ghi file tổng hợp của tất cả các năm
write_csv(allData, paste0(output_folder, "TH2_FullData_22166054.csv"))
