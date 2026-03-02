# EMBRACE GI Specific vs Pooled Toxicity Risk 定义

生成时间: 2026-03-02 22:05:31.318486

## 一、审核结论
1. 现有项目已明确 pooled G>=2 / pooled G>=3 不是单项终点算术相加，这一点在 SOP 正文和 GI briefing 中已成立。
2. 现有项目此前缺少与 pooled 对应的 `specific toxicity risk` 成对定义，容易导致读者只看到 pooled 边界，看不到单项终点的定位。
3. README / QUICK_START 此前也未把该术语边界单独写明，项目说明层存在解释缺口。

## 二、定义
### 1. Specific toxicity risk
指作者针对某一个明确症状或终点单独报告的风险，如 diarrhea G>=2、proctitis G>=2、bleeding G>=2、flatulence G>=2。
它反映的是单一终点在指定分级阈值下的风险，不能直接代表总体 GI 风险。

### 2. Pooled toxicity risk
指作者定义的 pooled/composite 终点风险，如 pooled G>=2 或 pooled G>=3。
它反映的是总体 GI 毒性风险，用于描述综合风险水平，不等于多个单项 specific toxicity risk 的算术相加。

## 三、推荐解释规则
1. 当报告 diarrhea、proctitis、bleeding、flatulence 时，应标注为 specific toxicity risk。
2. 当报告 pooled G>=2 或 pooled G>=3 时，应标注为 pooled/composite toxicity risk。
3. 不应用 pooled 风险替代单项终点解释，也不应用单项终点之和替代 pooled 风险。
4. 对 low/high intensity 情景，应同时交代 EBRT 与 OAR 组成条件。

## 四、本项目中对应示例
- Specific toxicity risk: Low intensity 下 diarrhea G>=2 5y = 6.9%，proctitis G>=2 5y = 3.9%，bleeding G>=2 5y = 4.1%，flatulence G>=2 5y = 4.6%。
- Pooled toxicity risk: Low intensity 下 pooled G>=2 5y = 17.3%，pooled G>=3 5y = 1.6%。
- High intensity 下同理：specific 终点单列，pooled 终点单列。

## 五、参考文献
1. Spampinato S, Fokdal LU, Pötter R, et al. Severity and Persistency of Late Gastrointestinal Morbidity in Patients with Locally Advanced Cervical Cancer: An EMBRACE Analysis. Int J Radiat Oncol Biol Phys. 2022;112:178-188.
2. National Cancer Institute. Common Terminology Criteria for Adverse Events (CTCAE) v3.0. Published August 9, 2006.

