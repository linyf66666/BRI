
#####数据清洗#####
setwd('/Users/yifenlin/Documents/课题ing/糖尿病代谢组/CKB/BRI')
list.files()
outcome<-read.csv('analysis.csv')
baseline<-read.csv('data_baseline_questionnaires.csv')
colnames(baseline)
select<-baseline[,c('csid','region_is_urban','is_female','age_at_study_date_x100',"highest_education","household_income",
                    "alcohol_category","smoking_category","self_rated_health","diabetes_diag","chd_diag","stroke_or_tia_diag","hypertension_diag","taking_aspirin",
                    "taking_ace_i","taking_beta_blocker","taking_diuretics","taking_statins","taking_chlor_metaformin",     
                    "taking_insulin","kidney_dis_diag","cancer_diag","standing_height_mm","waist_mm","hip_mm","waist_hip_ratio",'weight_kg_x10',
                    "used_blood_pressure_drugs","sbp_mean","dbp_mean" )]
data<-merge(outcome,select,all.x = TRUE,by.x = 'csid')
table(data$alcohol_category)


library(dplyr)

# 假设你的数据框名为df
data <- data %>%
  mutate(
    # 新建education列
    education = case_when(
      highest_education %in% c(0, 1) ~ 0,   # 0和1编码为0
      highest_education == 2 ~ 1,           # 2编码为1
      highest_education == 3 ~ 2,           # 3编码为2
      TRUE ~ 3                              # 其余情况编码为3
    ),
    alc = case_when(
      alcohol_category %in% c(1, 3, 4) ~ 0,   # 0和1编码为0
      alcohol_category %in% c(2, 5) ~ 1,           # 3编码为2
      TRUE ~ 2                              # 其余情况编码为3
    ),
    smoking = case_when(
      smoking_category %in% c(1,2) ~ 0,   # 0和1编码为0
      smoking_category %in% c(3) ~ 1,           # 3编码为2
      TRUE ~ 2                              # 其余情况编码为3
    ),
    # 新建income列
    income = case_when(
      household_income %in% c(0, 1, 2, 3) ~ 0,  # 0-3编码为0
      household_income %in% c(4, 5) ~ 1,         # 4和5编码为1
      TRUE ~ NA_real_                           # 其余值设为缺失
      ),
    age=age_at_study_date_x100/100,
    BMI=(weight_kg_x10/10)/((standing_height_mm/1000)^2),
    BRI=364.2-365.5*((1-(((waist_mm/10)/(2*3.1415926))^2)/((0.5*standing_height_mm/10)^2))^0.5)
  )

# 检查新列
table(data$education, data$highest_education, useNA = "always")
table(data$income, data$household_income, useNA = "always")
data$BMI

data_analysis<-data[,c("csid","CKD_inc","CKD_follow","region_is_urban","is_female","diabetes_diag","chd_diag","stroke_or_tia_diag",
                       "hypertension_diag","taking_aspirin","taking_ace_i","taking_beta_blocker","taking_diuretics","taking_statins",           
                       "taking_chlor_metaformin","taking_insulin","kidney_dis_diag","cancer_diag","waist_hip_ratio","sbp_mean","dbp_mean",
                       "education","age","BMI","BRI",'alc','smoking','income','waist_mm'    )]
# 筛选数据：移除四个疾病变量中任何一个为1的观测
data_analysis_clean <- data_analysis %>%
  filter(
    # 保留冠心病(chd_diag)不等于1或缺失的观测
    is.na(chd_diag) | chd_diag != 1,
    # 保留中风/短暂性脑缺血(stroke_or_tia_diag)不等于1或缺失的观测
    is.na(stroke_or_tia_diag) | stroke_or_tia_diag != 1,
    # 保留肾脏疾病(kidney_dis_diag)不等于1或缺失的观测
    is.na(kidney_dis_diag) | kidney_dis_diag != 1,
    # 保留癌症(cancer_diag)不等于1或缺失的观测
    is.na(cancer_diag) | cancer_diag != 1
  )
data_analysis2<-data_analysis_clean[,c("csid","CKD_inc","CKD_follow","region_is_urban","is_female","diabetes_diag",
                       "hypertension_diag","taking_aspirin","taking_ace_i","taking_beta_blocker","taking_diuretics","taking_statins",           
                       "taking_chlor_metaformin","taking_insulin","waist_hip_ratio","sbp_mean","dbp_mean","education","age","BMI","BRI",'alc','smoking','income','waist_mm'     )]


# 加载必要的包
library(dplyr)

# 创建缺失情况分析函数
missing_analysis <- function(df) {
  # 计算每列的缺失数量和比例
  missing_stats <- data.frame(
    Variable = names(df),
    Missing_Count = colSums(is.na(df)),
    Missing_Percent = round(colMeans(is.na(df)) * 100, 2),
    NonMissing_Count = colSums(!is.na(df))
  ) %>%
    arrange(desc(Missing_Count))
  
  # 添加总行数信息
  total_rows <- nrow(df)
  missing_stats$Total_Rows <- total_rows
  
  # 重新排列列顺序
  missing_stats <- missing_stats %>% 
    select(Variable, Total_Rows, NonMissing_Count, Missing_Count, Missing_Percent)
  
  return(missing_stats)
}

# 应用函数到数据框
missing_report <- missing_analysis(data_analysis2)

# 打印结果
print(missing_report)

# 可视化缺失情况
library(ggplot2)

ggplot(missing_report, aes(x = reorder(Variable, -Missing_Percent), y = Missing_Percent)) +
  geom_bar(stat = "identity", fill = "steelblue") +
  geom_text(aes(label = paste0(Missing_Percent, "%")), 
            position = position_dodge(width = 0.9), 
            vjust = -0.5, size = 3) +
  labs(title = "变量缺失值比例", 
       x = "变量", 
       y = "缺失值比例 (%)") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))



# 将药物变量缺失值填补为0
drug_vars <- c("taking_chlor_metaformin", "taking_insulin", "taking_aspirin", 
               "taking_ace_i", "taking_beta_blocker", "taking_diuretics", "taking_statins")

data_analysis2 <- data_analysis2 %>%
  mutate(across(all_of(drug_vars), ~ ifelse(is.na(.), 0, .)))

# 剔除BMI缺失的观测
data_analysis2 <- data_analysis2 %>%
  filter(!is.na(BMI))

# 验证处理结果
cat("药物变量缺失填补后:\n")
sapply(data_analysis2[drug_vars], function(x) sum(is.na(x)))

cat("\nBMI缺失剔除后观测数:", nrow(data_analysis2), "\n")
cat("BMI缺失比例:", mean(is.na(data_analysis2$BMI)), "\n")

# 检查其他变量的缺失情况（可选）
missing_summary <- data_analysis2 %>%
  summarise(across(everything(), ~ sum(is.na(.))))
print(missing_summary)



#####回归模型连续变量#####
# 加载必要的包
library(survival)
library(tidyverse)

# 确保分类变量转换为因子
data_analysis2 <- data_analysis2 %>%
  mutate(
    region_is_urban = factor(region_is_urban),
    is_female = factor(is_female),
    diabetes_diag = factor(diabetes_diag),
    hypertension_diag = factor(hypertension_diag),
    education = factor(education),
    alc = factor(alc),
    smoking = factor(smoking),
    income = factor(income)
  )

# 构建Cox回归模型
model1 <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI, data = data_analysis2)

model2 <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI + age + is_female, 
                data = data_analysis2)

model3 <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI + age + is_female + 
                  region_is_urban + income + smoking + alc + education + 
                  diabetes_diag + hypertension_diag, 
                data = data_analysis2)

model4 <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI + age + is_female + 
                  region_is_urban + income + smoking + alc + education + 
                  diabetes_diag + hypertension_diag+BMI, 
                data = data_analysis2)

model5 <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI + age + is_female + 
                     region_is_urban + income + smoking + alc + education + 
                     diabetes_diag + hypertension_diag+BMI+waist_mm, 
                   data = data_analysis2)

# 汇总模型结果
summary_model1 <- summary(model1)
summary_model2 <- summary(model2)
summary_model3 <- summary(model3)
summary_model4 <- summary(model4)
summary_model5 <- summary(model5)

# 检查BRI与CKD的非线性关系
library(splines)
model_nonlinear <- coxph(Surv(CKD_follow, CKD_inc) ~ ns(BRI, df = 3) + age + is_female + 
                           region_is_urban + income + smoking + alc + education + 
                           diabetes_diag + hypertension_diag+BMI+waist_hip_ratio, 
                         data = data_analysis2)
plot(predict(model_nonlinear, type = "terms")[,1], 
     xlab = "BRI", ylab = "Log Hazard Ratio",
     main = "Nonlinear Relationship between BRI and CKD Risk")



####回归模型分类变量####
# 加载必要的包
library(survival)
library(dplyr)
library(tidyr)
library(broom)

# 1. 将BRI转换为三等分的分类变量
data_analysis2 <- data_analysis2 %>%
  mutate(
    BRI_tertile = cut(BRI, 
                      breaks = quantile(BRI, probs = c(0, 1/4, 2/4,3/4, 1), na.rm = TRUE),
                      include.lowest = TRUE,
                      labels = c("T1", "T2", "T3",'T4'))
  )

# 2. 将分类变量转换为因子类型
data_analysis2 <- data_analysis2 %>%
  mutate(
    region_is_urban = factor(region_is_urban),
    is_female = factor(is_female),
    diabetes_diag = factor(diabetes_diag),
    hypertension_diag = factor(hypertension_diag),
    education = factor(education),
    smoking = factor(smoking),
    alc = factor(alc),
    income = factor(income),
    BRI_tertile = relevel(factor(BRI_tertile), ref = "T1")  # 以最低分位为参照
  )

# 3. 构建Cox比例风险模型
models <- list()

# 模型1: 单因素模型
models[[1]] <- coxph(
  Surv(CKD_follow, CKD_inc) ~ BRI_tertile,
  data = data_analysis2
)

# 模型2: 调整年龄和性别
models[[2]] <- coxph(
  Surv(CKD_follow, CKD_inc) ~ BRI_tertile + age + is_female,
  data = data_analysis2
)

# 模型3: 额外调整社会人口学和疾病因素
models[[3]] <- coxph(
  Surv(CKD_follow, CKD_inc) ~ BRI_tertile + age + is_female + 
    region_is_urban + income + smoking + alc + education + 
    diabetes_diag + hypertension_diag,
  data = data_analysis2
)

# 模型4: 额外调整BMI
models[[4]] <- coxph(
  Surv(CKD_follow, CKD_inc) ~ BRI_tertile + age + is_female + 
    region_is_urban + income + smoking + alc + education + 
    diabetes_diag + hypertension_diag + BMI,
  data = data_analysis2
)

# 模型5: 额外调整腰臀比
models[[5]] <- coxph(
  Surv(CKD_follow, CKD_inc) ~ BRI_tertile + age + is_female + 
    region_is_urban + income + smoking + alc + education + 
    diabetes_diag + hypertension_diag + BMI + waist_hip_ratio,
  data = data_analysis2
)

# 加载必要的包
library(survival)
library(tidyverse)
library(broom)

# 创建分组变量
data_analysis2 <- data_analysis2 %>%
  mutate(
    # BMI分组: <24 vs >=24
    BMI_group = factor(ifelse(BMI < 24, "<24", "≥24"), 
                       levels = c("<24", "≥24")),
    
    # 腰臀比分组: 基于性别特定阈值
    whr_group = factor(
      ifelse((is_female == 1 & waist_hip_ratio < 0.85) | 
               (is_female == 0 & waist_hip_ratio < 0.9), 
             "健康", "异常"),
      levels = c("健康", "异常")
    ),
    
    # 年龄分组: 按中位数分组
    age_group = factor(ifelse(age < median(age, na.rm = TRUE), "<中位数", "≥中位数"),
                       levels = c("<中位数", "≥中位数"))
  )

# 定义完整模型公式 (模型5)
full_model_formula <- Surv(CKD_follow, CKD_inc) ~ BRI + age + is_female + 
  region_is_urban + income + smoking + alc + education + diabetes_diag + 
  hypertension_diag + BMI + waist_hip_ratio

# 亚组分析函数
subgroup_analysis <- function(subgroup_var, data) {
  # 添加交互项
  interaction_formula <- update(full_model_formula, 
                                as.formula(paste(". ~ . + BRI *", subgroup_var)))
  
  # 拟合交互模型
  interaction_model <- coxph(interaction_formula, data = data)
  
  # 获取交互作用p值
  interaction_p <- broom::tidy(interaction_model) %>%
    filter(str_detect(term, "BRI:")) %>%
    pull(p.value)
  
  # 获取亚组水平
  subgroup_levels <- levels(factor(data[[subgroup_var]]))
  
  # 在每个亚组内拟合模型
  subgroup_results <- map_dfr(subgroup_levels, ~ {
    sub_data <- data[data[[subgroup_var]] == .x, ]
    
    if (nrow(sub_data) > 0) {
      model <- coxph(full_model_formula, data = sub_data)
      tidy_model <- broom::tidy(model, conf.int = TRUE) %>%
        filter(term == "BRI") %>%
        mutate(
          HR = exp(estimate),
          CI_low = exp(conf.low),
          CI_high = exp(conf.high),
          Subgroup = .x,
          N = nrow(sub_data),
          Events = sum(sub_data$CKD_inc, na.rm = TRUE)
        ) %>%
        select(Subgroup, HR, CI_low, CI_high, N, Events)
    } else {
      NULL
    }
  })
  
  # 返回结果
  list(
    subgroup = subgroup_var,
    interaction_p = interaction_p,
    results = subgroup_results
  )
}

# 定义所有亚组变量
subgroup_vars <- c(
  "age_group", "is_female", "education", "income", 
  "smoking", "alc", "diabetes_diag", "hypertension_diag",
  "region_is_urban", "BMI_group", "whr_group"
)

# 进行所有亚组分析
all_subgroup_results <- map(subgroup_vars, ~ subgroup_analysis(.x, data_analysis2))

# 整理结果
final_results <- map_dfr(all_subgroup_results, function(res) {
  res$results %>%
    mutate(
      Subgroup_Variable = res$subgroup,
      Interaction_P = res$interaction_p,
      HR_CI = sprintf("%.2f (%.2f-%.2f)", HR, CI_low, CI_high)
    ) %>%
    select(Subgroup_Variable, Subgroup, HR, CI_low, CI_high, HR_CI, 
           Interaction_P, N, Events)
})

# 打印结果
print(final_results)

# 可视化亚组分析结果
ggplot(final_results, aes(x = Subgroup, y = HR, ymin = CI_low, ymax = CI_high)) +
  geom_pointrange(size = 0.7, position = position_dodge(width = 0.8)) +
  geom_hline(yintercept = 1, linetype = "dashed", color = "red") +
  facet_wrap(~ Subgroup_Variable, scales = "free_x", ncol = 3) +
  scale_y_log10() +
  labs(title = "亚组分析: BRI与CKD发病风险的关系",
       subtitle = "按不同基线特征分组",
       x = "亚组", y = "风险比 (HR) 和 95% 置信区间") +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = 45, hjust = 1),
        strip.text = element_text(size = 10, face = "bold"))

# 添加交互作用p值标签
final_results <- final_results %>%
  group_by(Subgroup_Variable) %>%
  mutate(Interaction_Label = sprintf("P for interaction = %.3f", first(Interaction_P)))

# 可视化主要结果（森林图）
ggplot(final_results, aes(x = HR, y = Subgroup)) +
  geom_point(aes(size = Events), shape = 15) +
  geom_errorbarh(aes(xmin = CI_low, xmax = CI_high), height = 0.1) +
  geom_vline(xintercept = 1, linetype = "dashed") +
  geom_text(aes(x = max(CI_high, na.rm = TRUE) * 1.2, 
                label = HR_CI), 
            hjust = 0, size = 3) +
  geom_text(aes(x = max(CI_high, na.rm = TRUE) * 1.5, 
                label = unique(final_results$Interaction_Label), 
                data = distinct(final_results, Subgroup_Variable, Interaction_Label),
                hjust = 0, size = 3, color = "blue") +
              facet_grid(Subgroup_Variable ~ ., scales = "free_y", space = "free_y") +
              scale_x_log10() +
              labs(title = "BRI与CKD发病风险的亚组分析",
                   x = "风险比 (HR) 和 95% 置信区间", y = "") +
              theme_bw() +
              theme(panel.spacing = unit(0.5, "lines"),
                    strip.text.y = element_text(angle = 0))
            
            
            
library(plotRCS)
rcsplot(data = data_analysis2,outcome = "CKD_inc",time = "CKD_follow",exposure = "BRI",
        xlim=c(-2,10),
        covariates = c('age', 'is_female', 'region_is_urban', 'income', 'smoking', 'alc', 'education', 'diabetes_diag', 'hypertension_diag', 'BMI', 'waist_mm'))



library(ggrcs)
library(rms)
library(ggplot2)
library(scales)
library(cowplot)
dd<-datadist(data_analysis2)
options(datadist='dd')
fit<- cph(Surv(CKD_follow,CKD_inc==1) ~ rcs(BRI,4)+age+is_female+region_is_urban+income+smoking+alc+education+
            diabetes_diag+hypertension_diag+BMI, x=TRUE, y=TRUE,data=data_analysis2)
ggrcs(data=data_analysis2,fit=fit,x="BRI")
#改变柱子颜色ggrcs(data=dt,fit=fit,x="age",histcol="blue")
#改变柱子宽度，默认是0.8ggrcs(data=dt,fit=fit,x="age",histcol="blue",histbinwidth=1)
#改变可信区间颜色ggrcs(data=dt,fit=fit,x="age",histcol="blue",histbinwidth=1,ribcol="green")
#改变可信区间透明度,ggrcs(data=dt,fit=fit,x="age",histcol="blue",histbinwidth=1,ribcol="green",ribalpha=0.5)
#更改X轴和Y轴和标题内容ggrcs(data=dt,fit=fit,x="age",histcol="blue",      histbinwidth=1,ribcol="green",ribalpha=0.5,xlab ="年龄",ylab="吸烟概率",title ="年龄和吸烟概率关系")
#关掉左轴ggrcs(data=dt,fit=fit,x="age",histcol="blue",      histbinwidth=1,ribcol="green",ribalpha=0.5,xlab ="年龄",ylab="吸烟概率",      title ="年龄和吸烟概率关系",lift=F)#双组ggrcs(data=dt,fit=fit,x="age",group="gender")
#自定义颜色ggrcs(data=dt,fit=fit,x="age",group="gender",groupcol=c("red","blue"),histbinwidth=1)
#更改左轴名字ggrcs(data=dt,fit=fit,x="age",group="gender",      groupcol=c("red","blue"),histbinwidth=1,ribalpha=0.5,xlab ="年龄",      ylab="吸烟HR",title ="年龄和吸烟概率关系",liftname="概率密度")
#调整字体位置ggrcs(data=dt,fit=fit,x="age",group="gender",      groupcol=c("red","blue"),histbinwidth=1,ribalpha=0.5,xlab ="年龄",      ylab="吸烟HR",title ="年龄和吸烟概率关系",px=10,py=18)
#风格定制  深海绿+黄金1ggrcs(data=dt,fit=fit,x="age",group="gender",colset = "A")

#####基线表#####
# 加载必要的包
library(tableone)
library(tidyverse)

# 创建BRI的三等分组
data_analysis2 <- data_analysis2 %>%
  mutate(
    BRI_tertile = ntile(BRI, 4),
    BRI_tertile = factor(BRI_tertile, 
                         levels = 1:4,
                         labels = c("Low BRI", "Medium BRI", "High BRI",'very high'))
  )

# 定义要展示的变量
vars <- c("age", "is_female", "region_is_urban", "education", "income", 
          "smoking", "alc", "diabetes_diag", "hypertension_diag",
          "taking_aspirin", "taking_ace_i", "taking_beta_blocker", 
          "taking_diuretics", "taking_statins", "taking_chlor_metaformin", 
          "taking_insulin", "BMI", "waist_hip_ratio",'waist_mm', "sbp_mean", "dbp_mean",
          "CKD_inc", "CKD_follow")

# 定义分类变量
cat_vars <- c("is_female", "region_is_urban", "education", "income", 
              "smoking", "alc", "diabetes_diag", "hypertension_diag",
              "taking_aspirin", "taking_ace_i", "taking_beta_blocker", 
              "taking_diuretics", "taking_statins", "taking_chlor_metaformin", 
              "taking_insulin")

# 创建Table1
table1 <- CreateTableOne(
  vars = vars,
  strata = "BRI_tertile",
  data = data_analysis2,
  factorVars = cat_vars,
  addOverall = TRUE,
  test = TRUE
)

# 输出表格结果
table1_output <- print(table1, 
                       showAllLevels = TRUE,
                       nonnormal = c("age", "BMI", "waist_hip_ratio", 
                                     "sbp_mean", "dbp_mean", "CKD_follow"),
                       exact = cat_vars,
                       quote = FALSE,
                       noSpaces = TRUE,
                       printToggle = FALSE)

# 添加事件率
ckd_inc_rate <- data_analysis2 %>%
  group_by(BRI_tertile) %>%
  summarise(
    Events = sum(CKD_inc, na.rm = TRUE),
    Person_years = sum(CKD_follow, na.rm = TRUE),
    Rate = round(Events / Person_years * 1000, 1)
  ) %>%
  mutate(Label = paste0(Events, "/", round(Person_years, 0), 
                        Rate = paste0(Rate, "/1000 PY")))
         

                                # 美化表格输出
                                table1_output <- cbind(Variable = rownames(table1_output), table1_output)
                                rownames(table1_output) <- NULL
                                
                                # 添加变量分组标签
                                table1_output <- table1_output %>%
                                  mutate(
                                    Category = case_when(
                                      Variable %in% c("age", "is_female") ~ "人口学特征",
                                      Variable %in% c("region_is_urban", "education", "income") ~ "社会经济因素",
                                      Variable %in% c("smoking", "alc") ~ "生活方式",
                                      Variable %in% c("diabetes_diag", "hypertension_diag") ~ "合并症",
                                      Variable %in% c("taking_aspirin", "taking_ace_i", "taking_beta_blocker", 
                                                      "taking_diuretics", "taking_statins", 
                                                      "taking_chlor_metaformin", "taking_insulin") ~ "用药情况",
                                      Variable %in% c("BMI", "waist_hip_ratio") ~ "人体测量指标",
                                      Variable %in% c("sbp_mean", "dbp_mean") ~ "血压指标",
                                      Variable %in% c("CKD_inc", "CKD_follow", "CKD events/Person-years", 
                                                      "Incidence rate (/1000 PY)") ~ "结局指标",
                                      TRUE ~ "其他"
                                    )
                                  ) %>%
                                  select(Category, everything())
                                
                                # 保存为CSV文件
                                write.csv(table1_output, "Table1_Baseline_by_BRI_Tertiles.csv", row.names = FALSE)
                                
                                # 打印表格
                                knitr::kable(table1_output, align = c("l", "l", rep("c", 4)), 
                                             caption = "表1: 按BRI三等分组分的基线特征") %>%
                                  kableExtra::kable_styling(bootstrap_options = c("striped", "hover")) %>%
                                  kableExtra::group_rows("人口学特征", 1, 3) %>%
                                  kableExtra::group_rows("社会经济因素", 4, 6) %>%
                                  kableExtra::group_rows("生活方式", 7, 8) %>%
                                  kableExtra::group_rows("合并症", 9, 10) %>%
                                  kableExtra::group_rows("用药情况", 11, 17) %>%
                                  kableExtra::group_rows("人体测量指标", 18, 19) %>%
                                  kableExtra::group_rows("血压指标", 20, 21) %>%
                                  kableExtra::group_rows("结局指标", 22, 24)

                                library(dplyr)
                                library(gtsummary)
                                library(rstatix)
                                library(ggplot2)
                                
                                # 1. 计算各BRI分组的年龄和BMI统计量
                                age_summary <- data_analysis2  %>%
                                  summarise(
                                    n = n(),
                                    mean_age = mean(age, na.rm = TRUE),
                                    sd_age = sd(age, na.rm = TRUE),
                                    min_age = min(waist_mm, na.rm = TRUE),
                                    max_age = max(waist_mm, na.rm = TRUE)
                                  ) %>%
                                  mutate(age_summary = sprintf("%.1f ± %.1f", mean_age, sd_age))

                                
                                
df <- data_analysis2 %>% mutate(
        BRI_quartile = cut(BRI,breaks = quantile(BRI, probs = seq(0, 1, 0.25), include.lowest = TRUE, na.rm = TRUE,labels = c("Q1 (Lowest)", "Q2", "Q3", "Q4 (Highest)")))
                                  
                                
                                results <- data_analysis2 %>%
                                  group_by(BRI_tertile) %>%
                                  summarise(
                                    n = n(),
                                    
                                    # 年龄
                                    age_mean = mean(age, na.rm = TRUE),
                                    age_sd = sd(age, na.rm = TRUE),
                                    age_summary = sprintf("%.1f ± %.1f", age_mean, age_sd),
                                    
                                    # BMI
                                    bmi_mean = mean(BMI, na.rm = TRUE),
                                    bmi_sd = sd(BMI, na.rm = TRUE),
                                    bmi_summary = sprintf("%.1f ± %.1f", bmi_mean, bmi_sd),
                                    
                                    # 腰围(WC)
                                    wc_mean = mean(waist_mm, na.rm = TRUE),
                                    wc_sd = sd(waist_mm, na.rm = TRUE),
                                    wc_summary = sprintf("%.1f ± %.1f", wc_mean, wc_sd),
                                    
                                    # 腰臀比(WHR)
                                    whr_mean = mean(waist_hip_ratio, na.rm = TRUE),
                                    whr_sd = sd(waist_hip_ratio, na.rm = TRUE),
                                    whr_summary = sprintf("%.2f ± %.2f", whr_mean, whr_sd)
                                  ) 
                                                                
                                
#####交互作用检验####
models <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI + age + is_female + region_is_urban + 
                  income + smoking + alc + education + diabetes_diag + hypertension_diag, data = data_analysis2)
以下是模型中的连续变量及详细分类：
region_is_urban:0,1
data_analysis2$
smoking:0,1,2
income:0,1
alc::0,1,2
education::0,1,2,3
hypertension_diag:0,1
diabetes_diag:0,1
is_female:0,1

请帮我根据这些连续变量做亚组分析，给出总的p for interaction


# 加载必要的包
library(survival)
library(dplyr)
library(forestplot)

full_formula <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI*age+ BRI + age + is_female + region_is_urban + 
                        income + smoking + alc + education + diabetes_diag + hypertension_diag  + BMI, data = data_analysis2)

reduced_formula <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI + age + is_female + region_is_urban + 
                           income + smoking + alc + education + diabetes_diag + hypertension_diag  + BMI, data = data_analysis2)
  

lrt <- anova(full_formula, reduced_formula, test = "LRT")
p_int <- lrt[2, "Pr(>|Chi|)"]
p_int
data_analysis3<-subset(data_analysis2,region_is_urban == 0)
reduced_formula <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI + age + is_female + region_is_urban + 
                           income + smoking + alc + education + diabetes_diag + hypertension_diag + BMI, data = data_analysis3)
summary(reduced_formula)
data_analysis3<-subset(data_analysis2,region_is_urban == 1)
reduced_formula <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI + age + is_female + region_is_urban + 
                           income + smoking + alc + education + diabetes_diag + hypertension_diag + BMI, data = data_analysis3)
summary(reduced_formula)
data_analysis3<-subset(data_analysis2,education == 2)
reduced_formula <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI + age + is_female + region_is_urban + 
                           income + smoking + alc + education + diabetes_diag + hypertension_diag + BMI, data = data_analysis3)
summary(reduced_formula)
data_analysis3<-subset(data_analysis2,education == 3)
reduced_formula <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI + age + is_female + region_is_urban + 
                           income + smoking + alc + education + diabetes_diag + hypertension_diag + BMI, data = data_analysis3)
summary(reduced_formula)


data_analysis3<-subset(data_analysis2,age <60)
reduced_formula <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI + age  + is_female + region_is_urban + 
                           income + smoking + alc + education + diabetes_diag + hypertension_diag + BMI, data = data_analysis3)
summary(reduced_formula)
data_analysis3<-subset(data_analysis2,age >= 60)
reduced_formula <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI + age  + is_female + region_is_urban + 
                           income + smoking + alc + education + diabetes_diag + hypertension_diag + BMI, data = data_analysis3)
summary(reduced_formula)

##### ph假设####
# 加载必要的包
library(survival)
library(survminer)
library(dplyr)

cox_model <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI + age + is_female + region_is_urban + 
                           income + smoking + alc + education + diabetes_diag + hypertension_diag  + BMI, data = data_analysis2)
# 比例风险假设检验
ph_test <- cox.zph(cox_model)

print(ph_test)
plot(ph_test, var = "BRI", main = "BRI")
# 可视化Schoenfeld残差
ph_plot <- ggcoxzph(ph_test, font.main = 12)
print(ph_plot$)

# 使用稳健方差估计（"robust"选项）
models_robust <- coxph(Surv(CKD_follow, CKD_inc) ~ BRI + age + is_female + 
                         region_is_urban + income + smoking + alc + education + 
                         diabetes_diag + hypertension_diag + BMI,
                       data = data_analysis2,
                       robust = TRUE)  # 关键参数

# 检查结果
summary(models_robust)
write.csv(data_analysis2,'data3.csv')



data_analysis2 <- data_analysis2 %>%
  mutate(
    BRI_quartile = cut(BRI,
                       breaks = bri_quantiles,
                       labels = c("Q1 (Lowest)", "Q2", "Q3", "Q4 (Highest)"),
                       include.lowest = TRUE))

# 检查分组分布
bri_distribution <- data_analysis2 %>%
  count(BRI_quartile) %>%
  mutate(Percentage = n / sum(n) * 100)
