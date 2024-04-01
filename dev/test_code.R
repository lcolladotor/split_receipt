library("magick")
library("magrittr")
library("tesseract")

img <- image_read("~/Downloads/IMG_0712.jpeg")
img <- image_read("a3080d75-fcb0-4b6c-8132-eb69c2c50199.JPG")

img_mod <- img %>%
    image_resize("2000x") %>%
    image_convert(type = "Grayscale") %>%
    image_deskew() %>%
    image_trim(fuzz = 40) %>%
    image_reducenoise() %>%
    image_quantize()

img_mod

text <- img_mod %>%
    image_write(format = "png", density = "300x300") %>%
    tesseract::ocr()
cat(text)


text <- img %>%
    image_deskew() %>%
    image_rotate(10) %>%
    # image_resize("2000x") %>%
    image_convert(type = 'Grayscale') %>%
    image_trim(fuzz = 40) %>%
    # image_reducenoise(5) %>%
    image_write(format = 'png', density = '300x300') %>%
    tesseract::ocr()

cat(text)
as.numeric(gsub("\\,", ".", stringr::str_extract_all(text, "[0-9]+(\\.|\\,)[0-9]+")[[1]]))

img %>%
    image_deskew() %>%
    image_rotate(10) %>%
    # image_resize("2000x") %>%
    image_convert(type = 'Grayscale') %>%
    image_trim(fuzz = 40) %>%
    # image_reducenoise(5) %>%
    image_write("~/Desktop/test.png", format = 'png', density = '300x300')



shinyuieditor::launch_editor(app_loc = "~/Desktop/split_receipt/")
