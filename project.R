library(tidyverse)
# 1) قراءة البيانات
data <- read_csv("academic Stress level - maintainance 1.csv")

# 2) حذف عمود Timestamp لأنه ما يفيدنا
data <- data %>% select(-Timestamp)

# 3) نظرة سريعة
glimpse(data)
head(data)

colSums(is.na(data))

# معرفة أكثر قيمة متكررة في Study Environment
mode_env <- data %>%
  count(`Study Environment`) %>%
  arrange(desc(n)) %>%
  slice(1) %>%
  pull(`Study Environment`)

# تعويض القيمة الناقصة
data <- data %>%
  mutate(`Study Environment` = if_else(
    is.na(`Study Environment`),
    mode_env,
    `Study Environment`
  ))

# تأكيد إن ما في قيم مفقودة
colSums(is.na(data))

# توزيع الضغط الأكاديمي
ggplot(data, aes(x = `Rate your academic stress index`)) +
  geom_bar(fill = "steelblue") +
  labs(
    title = "Distribution of Academic Stress Level",
    x = "Academic Stress Index",
    y = "Number of Students"
  ) +
  theme_minimal()

# ضغط الزملاء vs الضغط الأكاديمي
ggplot(data, aes(
  x = `Peer pressure`,
  y = `Rate your academic stress index`
)) +
  geom_point(alpha = 0.6, color = "darkred") +
  geom_smooth(method = "lm", se = FALSE, color = "black") +
  labs(
    title = "Relationship Between Peer Pressure and Academic Stress",
    x = "Peer Pressure",
    y = "Academic Stress Index"
  ) +
  theme_minimal()

# بيئة الدراسة وتأثيرها على الضغط
ggplot(data, aes(
  x = `Study Environment`,
  y = `Rate your academic stress index`,
  fill = `Study Environment`
)) +
  geom_boxplot() +
  labs(
    title = "Effect of Study Environment on Academic Stress",
    x = "Study Environment",
    y = "Academic Stress Index"
  ) +
  theme_minimal()

# Linear Regression
# تحويل المتغيرات النصية إلى factors
data_ml <- data %>%
  mutate(across(where(is.character), as.factor))

# بناء نموذج الانحدار الخطي
linear_model <- lm(
  `Rate your academic stress index` ~ .,
  data = data_ml
)

# ملخص النموذج
summary(linear_model)

# Decision Tree
# تحميل مكتبة الشجرة
library(rpart)
library(rpart.plot)

# بناء نموذج Decision Tree
tree_model <- rpart(
  `Rate your academic stress index` ~ .,
  data = data_ml,
  method = "anova"
)

# رسم الشجرة
rpart.plot(tree_model)

