# Akamedika Medical Statistics — jamovi module

Prepared by **Haldun Akoğlu** · Akamedika (www.akamedika.com)

A jamovi module for the Akamedika medical statistics courses: dataset checks,
descriptives and Table 1, sample size, a test selection wizard, comparisons of
numeric and categorical outcomes that follow explicit decision rules, correlation,
risk measures (RR, OR, NNT/NNH), agreement (kappa, ICC, Bland-Altman), diagnostic
accuracy and ROC, each with a suggested methods and results paragraph, plus
interactive teaching simulations (*Akamedika Learn* menu).

- **Languages:** English and Turkish. Output follows jamovi's language by default;
  the *Results language* option in every analysis switches it (jamovi / Türkçe / English).
- **Licence:** GPL (>= 2). **Maintainer:** Haldun Akoğlu <haldunakoglu@akamedika.com>
- **Target:** jamovi 28 (R 4.6); also builds with jamovi 2.7.

Türkçe açıklama aşağıda: [Türkçe](#türkçe).

## Analyses (menu: **Akamedika**)

| Submenu | Analysis | What it does |
|---|---|---|
| (top) | **Dataset Analysis** | Variable types (stored, suggested, label), missing values with MAR checks and Little's MCAR test, missing data patterns, values and labels, data quality warnings (constant variables, high missingness, 99/999 codes, case-inconsistent categories, numbers stored as text, duplicate IDs), numeric summaries, outliers, frequencies and plots. |
| | **Descriptives** | Publication-ready Table 1 and a detailed table with every jamovi Descriptives statistic plus geometric and trimmed means, CI of the median, MAD, normality (flowchart rule), extreme value counts and the presentation chosen for Table 1; frequency tables, outlier list, highest and lowest values. |
| | **Sample Size** | 11 designs: means, ANOVA, proportions, chi-square, correlation, precision, Buderer, AUC, survival; dropout allowance and power curves. |
| | **Test Selection Wizard** | No data needed: the recommended test, the jamovi menu and the matching Akamedika analysis. |
| Comparison of Numerical Outcome | **Independent Groups** · **Dependent Groups** | Welch t / Mann-Whitney / Welch ANOVA + Games-Howell / Kruskal-Wallis + Dunn / robust ANOVA; paired t / Wilcoxon / repeated measures ANOVA (GG/HF) / Friedman. Decision steps, normality (4 tests, histogram, Q-Q), outlier list, plot settings. |
| Comparison of Categorical Outcome | **Independent Groups** · **Dependent Groups** | Chi-square / Fisher / Fisher-Freeman-Halton with pairwise post-hoc; McNemar / Bowker / Cochran Q; rank-based tests for ordinal outcomes. Cross-tables with row/column/total percentages, stacked bar chart. |
| Relationship, Agreement and Risk | **Correlation** · **Kappa** · **ICC and Bland-Altman** · **Risk Measures** · **Risk Calculator** | Pearson / Spearman / Kendall tau-b / point-biserial / phi / Cramér's V. Cohen and weighted kappa, PABAK, Fleiss and Light kappa; six ICC forms (Koo & Li); Bland-Altman bias and limits of agreement with CIs and a clinical acceptance limit. Risks, ARR/ARI, RR, RRR, OR, NNT/NNH (Altman), cohort/RCT and case-control designs, forest plot. |
| Diagnostic Tests | **Diagnostic Test (2×2)** · **ROC Analysis** · **Manual Calculator** | Sensitivity, specificity, PPV/NPV, LR+/LR−, accuracy, DOR, Youden; pre-test probability and Fagan nomogram. ROC: DeLong AUC, cut-off selection, comparison of curves. |

### Output conventions

- p values as `0.034` and `<0.001`; p < 0.05 in bold on a yellow background.
- Descriptive summaries with one more decimal than the data.
- Pairwise comparisons: Holm correction by default (Bonferroni optional); 2×2 chi-square with Yates continuity correction.
- Every comparison reports the difference with its 95% CI (mean difference, Hodges-Lehmann difference, difference in proportions with Newcombe CIs, correlation with Fisher z / Bonett-Wright CIs).
- Every analysis writes a methods and results paragraph as a template to check and edit.

### Decision rules (clinical research)

- **Parametric condition:** normal in every group (Shapiro-Wilk p > 0.05) **or** n ≥ 30 in every group, **and** no extreme values (Tukey, 3 × IQR).
- **Two independent groups:** Welch's t-test by default (Zimmerman 2004; Delacre, Lakens and Leys 2017); Levene-based choice is optional.
- **Three or more independent groups:** Welch ANOVA + Games-Howell, otherwise Kruskal-Wallis + Dunn; robust ANOVA optional.
- **Dependent measures:** paired t / Wilcoxon; two ordinal measurements on a scale with fewer than 5 categories → sign test (exact binomial); repeated measures ANOVA (Greenhouse-Geisser if ε < 0.75, otherwise Huynh-Feldt; Girden 1992) / Friedman + Dunn.
- **Table 1:** by default no p values and no confidence intervals; balance between the groups by the standardized mean difference (SMD), as CONSORT 2025 advises against inferential statistics for baseline differences. p values and differences with 95% CIs remain options (in a randomised trial p for information only).
- **Nominal outcomes:** Fisher when any expected count < 5 in a 2×2 table; Fisher-Freeman-Halton when > 20% of expected counts < 5 or any < 1 in larger tables.

References: Zimmerman DW. *Br J Math Stat Psychol* 2004;57:173–81 · Delacre M, Lakens D,
Leys C. *Int Rev Soc Psychol* 2017;30:92–101 · Holm S. *Scand J Stat* 1979;6:65–70 ·
Girden ER. *ANOVA: Repeated Measures*. Sage; 1992 · Altman DG, Bland JM. *BMJ* 1996;313:1200.

## Teaching simulations (menu: **Akamedika Learn**)

No data needed.

| Analysis | What it does |
|---|---|
| **Sampling Distribution: SE and CI** | Extended from the RVLS / onlinestatbook "Sampling Distributions" simulation: population shapes, animated samples, sampling distribution, observed and theoretical SE, CI coverage, the √n rule; mean, median and proportion. |
| **Paired vs Independent Groups** | A before-after study: the same people measured twice (correlation ρ, true change δ); every experiment analysed with the paired t-test and an independent-samples t-test (Welch, or Student). Same mean difference, different standard errors, CIs and power; the gain of pairing is √(1 − ρ). Five scenarios, teaching notes and exercises. |
| **Robustness of the t-Test and ANOVA** | From the RVLS / onlinestatbook "Robustness" simulation: two or three populations, each experiment analysed with Student / Welch / rank-based tests; false alarm rate or power with the Bradley band, p value distribution, preset scenarios. |

The simulations are JavaScript files in `inst/learn/`, embedded in Html results; their
p values match R exactly (`tests/learn_stats_check.R`).

## Example data

Two simulated datasets (no real patients) are in jamovi ▸ Open ▸ Data Library ▸ Akamedika:

- `akamedika_cohort` — 160 patients, treatment vs control: Table 1, comparisons, correlation, risk measures.
- `akamedika_diagnostic` — 120 cases: diagnostic test, ROC, kappa, ICC, Bland-Altman.

They are generated with a fixed seed by `tools/make_datasets.R`.

## Installation

From the jamovi library (once accepted): jamovi ▸ Modules ▸ jamovi library ▸ Akamedika.

Packaged release outside the library: `akamedika-jamovi-v<version>.zip` with four `.jmo`
files and `INSTALL.txt` (jamovi 28 / 2.7 × Apple Silicon Mac / Windows, Intel Mac, Linux);
install through jamovi ▸ Modules ▸ Manage installed ▸ Sideload.

## Development

- **Source:** this public repository mirrors the module folder of the Akamedika workspace
  repository and is updated only with `tools/publish.sh` (one commit and a `v<version>` tag per release).
- **Build and install locally (macOS):** `tools/install.sh`; `tools/jmc.sh` uses the system `node`.
- **Translations:** source strings are English. Turkish lives in `tools/i18n/tr.json`
  (analyses) and `tools/i18n/tr-learn.json` (Learn); `python3 tools/fill_po.py` merges them into `jamovi/i18n/tr.po`.
- **Tests:** `Rscript tests/validate_utils.R` compares the module's own methods with reference
  packages (DescTools, pROC, epiR, WRS2, rstatix, pwr, base R); `Rscript tests/run_analyses.R`
  runs every analysis on simulated data; `tests/jamovi_engine.sh` runs analyses with jamovi's own R.

## Roadmap

- Survival: Kaplan-Meier, log-rank, Cox
- More test selection branches: one-sample tests, ANCOVA on baseline, equivalence / non-inferiority
- More Akamedika Learn simulations (regression to the mean, 2×2 and chi-square, effect size and power, correlation and regression, partitioning of variance in ANOVA)

## Release notes

### Unreleased

Changes for the next version are listed here (in English; a Turkish note may follow in the Turkish section).

### Versions

- **0.4.43** (19 December 2026): Two paired ordinal measurements on a scale with fewer than 5 defined categories are compared with the sign test (exact binomial): counts and percentages of pairs that went up, down or stayed the same (unchanged pairs are left out of the test), with the median of the paired differences and its binomial CI; 5 or more categories keep the Wilcoxon signed-rank test. The decision path shows the new step; the Test Selection Wizard states the rule. Table 1 now opens without p values or confidence intervals and with the SMD column (CONSORT 2025); p values and differences with 95% CIs remain options. Validated against `binom.test` and `DescTools::SignTest`.
- **0.4.42** (18 December 2026): The public repository is English first: README, installation notes (`tools/INSTALL.txt`, English with Turkish below) and release notes; the *Results language* option title is English in the source and translated to Turkish. Two simulated example datasets in the jamovi Data Library (`data/`, `tools/make_datasets.R`); `MASS` added to Imports. Remaining calculation audit items: the Games-Howell table shows only the adjusted p (it is adjusted by construction); kappa with a standard error of 0 shows no confidence interval and kappa that cannot be computed (a single category) gives an explanatory sentence instead of NaN; Bland-Altman notes the number of pairs; ordinal SMD in Table 1 uses Yang-Dalton over the categories (as tableone); the variance ratio is ∞ when one group is constant. New Akamedika Learn simulation *Paired vs Independent Groups* (`learneslestirme`). The same people are measured before and after (correlation ρ, true change δ); every experiment is analysed with the paired t-test and with an independent-samples t-test (Welch, or Student as an option). Panels: population, latest experiment (one line per person, both confidence intervals), intervals of the last 20 experiments, power (or the false alarm rate with Bradley's band when δ = 0) and the standard error ratio √(1 − ρ); five scenarios, panel explanations, teaching notes and exercises. The browser t-tests and intervals match R `t.test`. The *Results language* title is English in the Learn analyses too.
- **0.4.41** (17 December 2026): Akamedika Learn joined this module (own *Akamedika Learn* menu with two simulations). Calculation audit fixes checked against reference packages: no crash with a constant group or constant paired differences; Hodges-Lehmann estimates by definition (as DescTools); Yuen CI with equal trimmed means; McNemar-Bowker for 3×3 and larger tables; Fisher / Fisher-Freeman-Halton p for phi / Cramér's V and pairwise tables with small expected counts; exact p for Spearman / Kendall in small samples; Light kappa from unweighted kappas; Bland-Altman limits of agreement always ±1.96 SD, with a three-way verdict on the clinical acceptance limit based on the outer CI limits; zero-cell rules for RR, OR and the diagnostic metrics (0.5 correction only where needed, with an explanatory note); Cochran-Armitage trend test for binary variables in Table 1 (as DescTools); sample size precision with finite population correction and continuity-corrected power curves.
- **0.4.40** (1 November 2026): Method revision: Holm correction for pairwise comparisons; Yates-corrected 2×2 chi-square in every panel (Cramér's V / phi from the uncorrected χ²); Greenhouse-Geisser if ε < 0.75, otherwise Huynh-Feldt; extreme values by Tukey 3 × IQR only; distance to the box edge in IQR units in the outlier list; type 7 quantiles; the mean ≥ 2 SD rule for non-negative variables (Altman and Bland 1996); Table 1 p values for information only in randomised trials. Analyses saved with earlier versions still open.
- **0.4.39** (1 November 2026): Author and maintainer Haldun Akoğlu with Akamedika (`0000.yaml`, `DESCRIPTION`); public repository for the jamovi library and `tools/publish.sh`.
- **0.4.38** (1 November 2026): Turkish wording and abbreviations (OR, LR+ / LR−, decimal comma, non-causal risk sentences for observational data); floating point rounding fixed for dropout allowance, proportions and NNT.

---

## Türkçe

Akamedika kursları için hazırlanmış, **Türkçe dil desteğine sahip** jamovi modülü.
jamovi'nin dili Türkçe olduğunda tüm menüler, seçenekler, tablolar ve rapor
cümleleri Türkçe görünür; diğer dillerde İngilizce çalışır.

Hedef sürüm: **jamovi 28.13** (R 4.6, jmvcore 28.3, ggplot2 4). jamovi 2.7 ile de derlenir.

### Analizler (menü: **Akamedika**)

| Alt menü | Analiz | Ne yapar |
|---|---|---|
| (başlıksız, ilk sırada) | **Veri Seti Analizi** | Ayrı tablolar: değişken türleri (tür, etiket, önerilen tür), eksik değerler (n, eksik, %, eksikliğin ilişkili olduğu değişkenler = MAR kontrolü), Little MCAR testi (EM; naniar ile doğrulandı), eksik veri örüntüleri ve haritası, değerler ve etiketler, veri kalitesi uyarıları (sabit değişken, yüksek eksiklik, 99/999 kodu, büyük/küçük harf farklı kategoriler, metin olarak saklanmış sayılar, tekrarlanan kimlik). Sayısal tablo (değişkenler sütunda veya satırda), aykırı/aşırı değer listesi, kategorik ve metin/kimlik tabloları, frekanslar, histogram ve sütun grafikleri. |
| Tanımlayıcı İstatistikler | **Tanımlayıcılar ve Tablo 1** | Yayına hazır Tablo 1 ve ayrıntılı döküm. Ayrıntılı tabloda jamovi Descriptives'in tüm istatistikleri (N, eksik, ortalama ve GA'sı, medyan, mod, toplam, SS, varyans, SH, aralık, min–maks, İKA, eşit grup eşik değerleri, yüzdelikler, çarpıklık/basıklık ve SH'leri) ile ekler: geometrik ortalama ve SS, trimmed ortalama, medyanın GA'sı, MAD, DK, SW p, normal mi (akış şeması kuralı), aşırı değer sayısı, sıfır/negatif, Tablo 1'deki sunum biçimi ve değeri; değişkenler sütunda veya satırda. Frekans tabloları, aykırı/aşırı değer listesi, en yüksek/en düşük değerler. |
| Çalışma Planlama | **Örneklem Büyüklüğü** | 11 tasarım: ortalamalar, ANOVA, oranlar, ki-kare, korelasyon, hassasiyet, Buderer, AUC, sağkalım; kayıp payı, güç eğrisi. |
| Test Seçimi | **Test Seçim Sihirbazı** | Veri gerekmez; önerilen test, jamovi menüsü ve ilgili Akamedika paneli. |
| Sayısal Sonuç Değişkeni | **Bağımsız Gruplar** · **Bağımlı Gruplar** | Welch t / MWU / Welch ANOVA + Games-Howell / KW + Dunn / Robust ANOVA; eşleştirilmiş t / Wilcoxon / rmANOVA (GG) / Friedman. Karar akışı, normallik (4 test, histogram, Q-Q), aykırı/aşırı değer listesi, grafik ayarları. |
| Kategorik Sonuç Değişkeni | **Bağımsız Gruplar** · **Bağımlı Gruplar** | Ki-kare / Fisher / Fisher-Freeman-Halton, ikili ki-kare post-hoc; McNemar / Bowker / Cochran Q; ordinalde sıralamaya dayalı testler (veya nominal gibi). Satır/sütun/toplam yüzdeli çapraz tablo, yığılmış sütun grafiği. |
| İlişki ve Risk | **İlişki / Korelasyon** · **Risk Ölçütleri: RR, OR, NNT** | Pearson / Spearman / Kendall tau-b / nokta-biserial / Phi / Cramér V. Risk: riskler, ARA/ARİ, RR, RRA/RRİ, OR, NNT/NNH (Altman, ∞ gösterimi), kohort/RKÇ ve vaka-kontrol, ki-kare/Fisher, forest grafiği, kursa uygun yorum. |
| Uyum | **Kategorik Uyum: Kappa** · **Sayısal Uyum: ICC ve Bland-Altman** | Cohen / ağırlıklı (doğrusal, karesel) kappa + GA, PABAK, gözlenen uyum, Fleiss kappa (bootstrap GA), Light kappa, ikili ve kategori bazında kappa, Landis & Koch yorumu, uyum ısı haritası. Altı ICC formu + GA (Koo & Li yorumu); Bland-Altman yanlılık ve uyum sınırları + GA, orantısal yanlılık, farkların normalliği, yüzde fark, klinik kabul sınırı, grafik. |
| Tanısal Testler | **Tanısal Test (Dört Gözlü Tablo)** · **ROC Analizi** | Duyarlılık, özgüllük, PPD/NPD, LR+/LR−, doğruluk, DOR, Youden, NND/NNM; satır/sütun yüzdeleri; test öncesi olasılık (tablodan veya elle), Fagan. ROC: DeLong AUC, optimal eşik, karşılaştırma. |
| Hesaplayıcılar (veri gerekmez) | **Tanısal Test Hesaplayıcı** · **Risk Hesaplayıcı** | a-b-c-d hücre sayılarını yazarak aynı çıktılar. |

Her analizde **Sonuç dili** (Results language) seçeneği vardır (jamovi / Türkçe / English):
tablolar, notlar, raporlar ve grafikler seçilen dilde üretilir. Seçenek paneli jamovi'nin
kendi dilini izler.

#### Karşılaştırma ve ilişki analizlerinde çıktılar

- **Test seçim adımları:** sıralı aşamalar oklarla bağlıdır. Birlikte değerlendirilen koşullar tek
  kutuda gösterilir: (Normal **VEYA** n ≥ 30) **VE** aşırı değer yok ⇒ parametrik test.
- **Normallik (seçmeli):** her grup için Shapiro-Wilk, Kolmogorov-Smirnov (Lilliefors),
  Anderson-Darling ve D'Agostino-Pearson K²; normal eğrili histogram ve Q-Q grafiği.
- **Aykırı/aşırı değer listesi (seçmeli):** Tukey kutu-çizgi 1,5×İKA (aykırı) ve 3×İKA (aşırı)
  sınırları; satır numarası, değer, yön ve yakın kutu kenarına uzaklık (İKA cinsinden; İKA = 0
  ise boş ve notlu). Yoksa "Yok" yazar.
- **Grafik ayarları:** tüm veri noktaları, eksenin sıfırdan başlaması, grafikte p değeri
  (iki grupta köprü, 3+ grupta anlamlı post-hoc çiftler), fark ve %95 GA (ortalama farkı,
  Hodges-Lehmann farkı veya oran farkı), X/Y eksen başlıkları, X etiket açısı (0°/45°/90°).

#### Raporlama kuralları

- p değerleri tüm tablolarda `0.034` ve `<0.001` biçiminde; p < 0.05 kalın ve sarı fonda (`R/00-polish.R`, `inst/akamedika/akm.css`).
- Tanımlayıcı özetler verinin ondalık sayısının bir fazlasıyla; en küçük/en büyük kaydedildiği gibi.
- Sunum için normallik (akış şeması): SW p > 0.05 → normal; p ≤ 0.05 ve n < 30 → normal değil; p ≤ 0.05 ve n ≥ 30 → çarpıklık-basıklık ölçütü (Kim 2013) ve negatif olamayan değişkende ortalama ≥ 2 SS (Altman ve Bland 1996); histogram / Q-Q biçimi gösterir. Test seçimi ise "(normal VEYA n ≥ 30) VE aşırı değer yok" kuralını izler; aşırı değer Tukey ölçütüyle (kutu kenarından 3×İKA'dan uzak) belirlenir.
- Çeyrekler ve yüzdelikler doğrusal enterpolasyonla (jamovi ve R ile aynı, tip 7); Tanımlayıcılar'da SPSS yöntemi (ağırlıklı ortalama) seçenek olarak durur.
- İkili karşılaştırmalarda (post-hoc) varsayılan düzeltme **Holm** (Bonferroni seçenek); 2×2 tabloda ki-kare **Yates süreklilik düzeltmeli** (Cramér V / Phi düzeltmesiz χ²'den).
- Her karşılaştırmada fark ve %95 GA tablosu: ortalama farkı (t); sıralama testlerinde varsayılan Hodges-Lehmann farkı (testle tutarlı GA), isteğe bağlı medyan farkı (Bonett-Price) ya da eşleştirilmiş farkların medyanı (binom GA); yüzde farkı (Newcombe; eşleştirilmişte Newcombe paired), korelasyon katsayısı (Fisher z; Spearman/Kendall için Bonett-Wright). Bağımsız sayısal gruplarda Welch ve robust testler ek tabloda.
- Grafiklerde jamovi temasının renk ölçekleri çıkarılır (`akmTheme`), modülün kendi renkleri kullanılır.
- Her analizin yorum metni Yöntem (testler, GA yöntemleri, etki büyüklüğü, duyarlılık analizleri) ve Bulgular (istatistik, etki büyüklüğü, fark ve %95 GA, duyarlılık sonucu) bölümlerinden oluşur; Veri Seti Analizi de veri hazırlığı / eksik veri metni üretir.
- Shapiro-Wilk için yalnızca p verilir.
- Düzeyler ve sıralama: kategorik bağımsızda % farkı için kategori seçimi (boş = ikili sonuç değişkeninde 2. düzey, çok kategoride tümü), grupların ve kategorilerin sırası (verideki / ters / sıklığa göre); kategorik bağımlıda kategori sırası; sayısal bağımsızda grup sırası (fark yönü); korelasyonda kategorileri ters çevirme (katsayının işareti); Tablo 1'de grup ve kategori sırası; Veri Seti Analizi'nde frekans sırası. Testler her zaman verideki ordinal sırayı kullanır, sıralama yalnızca gösterimi ve fark yönünü değiştirir.

#### Karar kuralları (klinik araştırma için)

Akış Şemaları v4 ile EZStatistics test seçicisi birlikte esas alındı; ayrıştıkları
noktalarda metodolojik olarak daha savunulabilir seçenek kullanıldı:

- **Parametrik koşul:** her grupta normal (Shapiro-Wilk p > 0.05) **veya** her grupta n ≥ 30,
  **ve** aşırı değer yok. Aşırı değer klinik verilerde (ör. CRP, prokalsitonin) ortalamayı
  bozduğu için karar ölçütü olarak tutuldu (v4).
- **2 bağımsız grup:** varsayılan **Welch t testi**. Önce Levene ile varyans testi yapıp
  sonra Student/Welch seçmek (iki aşamalı yöntem) I. tip hatayı şişirebilir
  (Zimmerman 2004); Welch varyanslar eşitken de neredeyse aynı sonucu verir
  (Delacre, Lakens ve Leys 2017). Levene'e dayalı seçim seçenek olarak duruyor.
- **3+ bağımsız grup:** Welch ANOVA + Games-Howell; şartlar yoksa **Kruskal-Wallis + Dunn**
  (klinik tablolarda medyan (İKA) ile uyumlu, hakemlerce bilinen). Robust ANOVA seçenek.
- **Bağımlı ölçümler:** eşleştirilmiş t (farkların normalliği) / Wilcoxon; iki sıralı ölçümde ölçek 5'ten az basamaklıysa işaret testi (kesin binom);
  rmANOVA (ε < 0,75 ise Greenhouse-Geisser, değilse Huynh-Feldt; Girden 1992) + Holm /
  Friedman + Dunn. Eksik veride MMRM uyarısı.
- **Tablo 1:** varsayılan olarak p ve GA yok; gruplar arası denge standartlaştırılmış ortalama farkla (SMD) değerlendirilir (CONSORT 2025 başlangıç farkları için çıkarımsal istatistik önermez). p ve %95 GA'lı fark seçenek olarak durur; randomize çalışmada p yalnız bilgi için.
- **Nominal:** 2×2'de herhangi bir beklenen değer < 5 → Fisher; daha büyük tablolarda
  hücrelerin > %20'si < 5 veya biri < 1 → Fisher-Freeman-Halton (kategori birleştirme uyarısı).
- **İlişki (EZStatistics):** iki sayısal ve normal → Pearson (doğrusallık uyarısı), değilse
  Spearman; sayısal + iki kategorili → normalse nokta-biserial, değilse Spearman;
  ordinal içeren ve bağlı değer varsa → Kendall tau-b; kategorik → Phi / Cramér V.

Kaynaklar: Zimmerman DW. A note on preliminary tests of equality of variances.
*Br J Math Stat Psychol* 2004;57:173–81. doi:10.1348/000711004849222 · Delacre M, Lakens D,
Leys C. Why psychologists should by default use Welch's t-test instead of Student's t-test.
*Int Rev Soc Psychol* 2017;30:92–101. doi:10.5334/irsp.82 · Holm S. A simple sequentially
rejective multiple test procedure. *Scand J Stat* 1979;6:65–70 · Girden ER. *ANOVA: Repeated
Measures*. Sage; 1992 · Altman DG, Bland JM. Detecting skewness from summary information.
*BMJ* 1996;313:1200. doi:10.1136/bmj.313.7066.1200

Kurslarda ayrı modül gerektiren bazı bileşenler bu modülün içinde hazır gelir: Robust ANOVA
(walrus), Friedman sonrası Dunn (Rj kodu),
ROC ve tanısal metrikler (DiagROC).

### Öğretim simülasyonları (menü: **Akamedika Learn**)

Kavram öğretmek için etkileşimli simülasyonlar; veri gerekmez. 0.4.41'e kadar ayrı
`akamedikalearn` modülüydü; 17 Aralık 2026'dan beri bu modülün içinde, jamovi'de ayrı
**Akamedika Learn** menüsünde.

| Analiz | Ne yapar |
|---|---|
| **Örnekleme Dağılımı: SH ve GA** (`ornekdagilim`) | RVLS / onlinestatbook "Sampling Distributions"tan genişletildi. Evren: normal, sağa/sola çarpık, düzgün, iki tepeli veya ikili (oran); μ, σ (veya p). Animasyonlu örneklem ve SH/GA hesabı adım adım; örnekleme dağılımı (+5 … +10 000 örneklem, otomatik), gözlenen ve kuramsal SH (σ/√n), "gerçek değer ± z·SH" bandı; son 40 GA ve birikimli kapsama; SH–n eğrisi (√n kuralı). İstatistik: ortalama (t/z), medyan (sıra istatistikleri), oran (Wald/Wilson). Sonuç panelinde n değiştirme ve yakınlaştırma, kuramsal değerler tablosu, öğretim notları ve alıştırmalar. |
| **Eşleştirilmiş ve Bağımsız Gruplar** (`learneslestirme`) | Önce-sonra çalışması: aynı kişiler iki kez ölçülür (korelasyon ρ, gerçek değişim δ); her deney eşleştirilmiş t testi ve bağımsız örneklem t testiyle (Welch, seçenekle Student) analiz edilir. Ortalama fark aynı, SH, GA ve güç farklı; eşleştirmenin kazancı √(1 − ρ). Beş senaryo, öğretim notları ve alıştırmalar; tarayıcıdaki t testleri ve aralıklar R `t.test` ile aynı. |
| **t Testi ve ANOVA'nın Robustluğu** (`saglamlik`) | RVLS / onlinestatbook "Robustness of t test and ANOVA"dan. İki ya da üç evren (normal, hafif/belirgin çarpık, kalın kuyruklu, %5 aykırı değerli, düzgün; her grupta n ve SS); her deney Student t / klasik ANOVA, Welch ve Mann-Whitney / Kruskal-Wallis ile analiz edilir. Son deney (noktalar, ortalama ± SS, p ve karar), yanlış alarm oranı ya da güç (Bradley bandı 0,5α–1,5α, %95 GA), p değerlerinin dağılımı, altı hazır senaryo, yorum kutusu, Akamedika karar kurallarına bağlanan notlar ve alıştırmalar. |

Simülasyonlar `inst/learn/` altındaki JavaScript dosyalarıdır (`stats.js`, `ui.js`,
`sampling.js`, `robust.js`; yardımcılar `R/00-learn.R`). jamovi'ye bağımlı değildir:
`AkmLearn.sampling(element, config)` herhangi bir web sayfasında da çalışır. Analiz bu
dosyaları yapılandırmasıyla (kritik değerler, çevrilmiş metinler) birlikte Html sonucunun
içine gömer; jamovi Html sonuçlarındaki satır içi betikleri çalıştırır. Tarayıcıdaki p
değerleri (t, Welch, Mann-Whitney, ANOVA, Welch ANOVA, Kruskal-Wallis) R ile birebir aynıdır.

### Kurulum

jamovi kütüphanesine kabul edildikten sonra: jamovi ▸ Modüller ▸ jamovi kütüphanesi ▸ Akamedika.

Hazır paket (kütüphane dışı dağıtım): dört `.jmo` ve `INSTALL.txt` (İngilizce, altında Türkçe) içeren
`akamedika-jamovi-v<sürüm>.zip`. Zip'i açın, jamovi sürümünüze ve bilgisayarınıza uyan `.jmo`'yu
seçin (jamovi 28 / 2.7 × Apple Silicon Mac / Windows, Intel Mac, Linux) → jamovi ▸ Modüller ▸
Yüklenenleri yönet ▸ Yan yükleme.

Dağıtım paketini üretmek (jamovi 28 ve jamovi 2.7 kurulu olmalı):

```bash
tools/release.sh
```

Paket `../../plugin-releases/akamedika-jamovi-v<sürüm>.zip` olarak yazılır, eskisi `_archive_/`ye taşınır.
Modül yalnız R kodudur; Windows/Intel türleri Apple Silicon derlemesinin `rVersion`'ı `x64` yapılmış
kopyasıdır.

#### Kaynak ve açık depo

Kaynağın aslı Akamedika çalışma alanı deposundaki `jamovi/akamedika/` klasörüdür (özel depo).
jamovi kütüphanesinin derlediği açık depo **https://github.com/drhaldun/akamedika-jamovi**
bu klasörün yansısıdır; orada doğrudan değişiklik yapılmaz. Bir sürümü yayınlamak için
değişiklikleri çalışma alanında commit edip:

```bash
tools/publish.sh
```

Betik commit edilmiş klasörü açık depoya tek commit olarak gönderir (yazar: sorumlu kişi,
`v<sürüm>` etiketiyle); çalışma alanının geçmişi ve commit e-postaları yayınlanmaz. Ardından
https://dev.jamovi.org/submit formu yeniden gönderilir ve e-postayla onaylanır.

Kaynaktan derleme ve bu bilgisayardaki jamovi'ye kurma (macOS, Apple Silicon):

```bash
tools/install.sh
```

`tools/jmc.sh`, jmvtools'un Rosetta gerektiren x86 node ikili dosyası yerine
sistemdeki `node`'u kullanır. Farklı bir jamovi için `JAMOVI_HOME=/Applications/jamovi.app tools/install.sh`.

### Çeviri iş akışı

Kullanıcıya görünen bir metni değiştirdikten sonra:

```bash
tools/jmc.sh --i18n . --update tr
```

```bash
python3 tools/fill_po.py
```

Çeviriler iki sözlükte (İngilizce → Türkçe): `tools/i18n/tr.json` analizlerin metinleri
(web hesap makinesi yalnız bunu okur), `tools/i18n/tr-learn.json` yalnız Akamedika Learn'ün
metinleri. `fill_po.py` ikisini birleştirip `tr.po`'ya yazar ve eksik çevirileri listeler;
iki dosyada aynı anahtar farklı çeviriyle olursa durur. R kodunda metinler `.('...')` ile işaretlenir;
kesme işaretli metinler çift tırnakla yazılmalıdır (`.("Student's t-test")`) ve
`jmvcore::format()` yer tutucularına `s`, `c`, `st`, `co` gibi adlar verilmemelidir
(`str`/`context` argümanlarıyla kısmi eşleşir).

### Testler

```bash
Rscript tests/validate_utils.R
```

Kendi yazılan yöntemleri referans paketlerle karşılaştırır (rstatix Games-Howell,
dunn.test, WRS2 t1way/lincon, aov/rstatix rmANOVA, Cochran Q, pROC DeLong/Youden,
epiR tanısal metrikler, power.t.test/pwr örneklem hesapları, AUC örneklemi için simülasyon).

```bash
Rscript tests/run_analyses.R
```

Tüm analizleri simüle veriyle çalıştırır; `tests/render_plots.R` grafikleri
`tests/out/` altına PNG olarak üretir.

```bash
Rscript tests/learn_stats_check.R
```

Akamedika Learn: `inst/learn/stats.js`'in p değerlerini ve dağılım fonksiyonlarını R ile
karşılaştırır (node gerekir; 124 karşılaştırma). `Rscript tests/learn_preview.R`
simülasyonları jamovi dışında çalıştırıp `tests/out/learn_*.html` sayfalarını yazar.

### Yol haritası

- Sağkalım: Kaplan-Meier, log-rank, Cox (kursta jsurvival)
- EZStatistics dalları: tek grup testleri, başlangıç ölçümüne göre ANCOVA, eşdeğerlik / aşağı olmama
- Akamedika Learn (onlinestatbook simülasyonlarından): ortalamaya gerileme, 2×2 ve ki-kare, etki büyüklüğü ve güç, korelasyon ve regresyon, tanımlayıcılar,
  ANOVA'da varyansın bölünmesi

### Sürüm notları (ayrıntılı, Türkçe)

İngilizce özet yukarıda, [Release notes](#release-notes) bölümünde.

- **0.4.43** (19 Aralık 2026): İki bağımlı sıralı ölçümde ölçeğin tanımlı basamak sayısı 5'ten azsa işaret testi (kesin binom): artan, azalan ve değişmeyen çiftlerin sayısı ve yüzdesi (değişmeyenler teste girmez), eşleştirilmiş farkların medyanı ve binom GA'sı; 5 ve daha çok basamakta Wilcoxon işaretli sıralar kalır (Haldun Akoğlu kararı). Karar akışında yeni adım; Test Seçim Sihirbazı kuralı yazar. Tablo 1 artık p ve GA olmadan, SMD sütunuyla açılır (CONSORT 2025; Haldun Akoğlu kararı, 1 Kasım kararının yerini alır); p ve %95 GA'lı fark seçenek olarak durur. `binom.test` ve `DescTools::SignTest` ile doğrulandı; sözlüğe 14 metin.
- **0.4.42** (18 Aralık 2026): Açık depo önce İngilizce (README, `tools/INSTALL.txt`, sürüm notları; Türkçe altta); dil seçeneğinin başlığı kaynakta İngilizce, Türkçesi çeviriden (Learn analizlerinde de). Akamedika Learn'e yeni simülasyon: **Eşleştirilmiş ve Bağımsız Gruplar** (`learneslestirme`); eşleştirilmiş t ile bağımsız t (Welch / Student) aynı deneyde, panellerde evren, son deney, son 20 deneyin aralıkları, güç (δ = 0'da Bradley bandıyla yanlış alarm oranı) ve √(1 − ρ) SH oranı. jamovi Veri Kütüphanesi'nde iki benzetim veri seti (`data/`, `tools/make_datasets.R`); `MASS` Imports'ta. Denetimin kalan maddeleri (`DENETIM_20261217.md` A10, C16–18, D9, D10): Games-Howell'de düzeltilmemiş p sütunu gizli ve nedeni notta; kappa SE = 0 iken GA boş, hesaplanamayan kappa (tek kategori) için tablo boş ve rapor cümlesi; Bland-Altman'da çift sayısı notu; Tablo 1'de ordinal SMD kategoriler üzerinden Yang-Dalton (tableone ile aynı); varyans homojenliğinde bir grup sabitse oran ∞. Sözlüğe 6 metin. Çeviri sözlüğü ikiye ayrıldı: `tools/i18n/tr.json` (analizler, 1688 anahtar) ve `tools/i18n/tr-learn.json` (Learn, 221 anahtar); `fill_po.py` ikisini birleştirir, `tr.po` değişmedi.
- **0.4.41** (17 Aralık 2026): Akamedika Learn bu modüle katıldı (Haldun Akoğlu kararı: tek modül). Ayrı **Akamedika Learn** menüsünde iki öğretim simülasyonu: Örnekleme Dağılımı: SH ve GA; t Testi ve ANOVA'nın Robustluğu. Kod `R/00-learn.R`, `R/ornekdagilim.b.R`, `R/saglamlik.b.R`, `inst/learn/*.js`; çeviriler `tools/i18n/tr.json`'a eklendi (196 metin, var olanlarla çakışma yok); testler `tests/learn_stats_check.R` (124 karşılaştırma) ve `tests/learn_preview.R`. `DESCRIPTION`'a `jsonlite` eklendi (jmvcore ile her jamovi sürümünde gelir). Denetim düzeltmeleri (Learn, `DENETIM_20261217.md` E1–E12): ikili evrende notlardaki SH √(p(1−p)/n) ile; medyan GA'sında beklenen kapsama binom kesin değeri (ör. n = 10'da %97,9; n çok küçükse aralık gerçek düzeyiyle etiketlenir), n < 10'da medyan bandı için büyük n yaklaşımı notu; kuramsal değerler tablosunda evren medyanı ve şekle göre medyan SH'si (1 / (2·f(M)·√n)); beklenen örneklem oranları [0, 1]'e kırpılır; Wilson cümlesi düzeltildi; robustlukta çarpık evren ve farklı SS'de medyanlar farklı olduğundan sıralama testinin anlamlı sonucu yanlış alarm sayılmaz (Bradley yargısı dışında); üç grupta "eşit n, farklı varyans" metni; uygulanabilir alıştırma; Bradley bandı küçük α'da doğru ondalıkla; %57 gibi düzeyler; %75 / %87,5'te sıra istatistiği sınırı. Robustlukta açıklama kutusu en az max(200, 10/α) deneyden sonra karar verir (α = 0,001'de 10 000) ve oran bandın dışındayken simülasyon oranının %95 GA'sı banda değiyorsa "liberal / tutucu" yerine "sınırda, deney ekleyin" der (turuncu çubuk); küçük α'da oranlar iki ondalıkla. İki simülasyonda her panelin başlığı altında "Bu panel ne gösteriyor?" açıklaması var (genel kullanıcı için düz dille, açık başlar, tıklayınca kapanır); ayar panelinde Görünüm › "Panel açıklamaları" ile tümü kapatılır. Ayrı `akamedikalearn` modülüyle kaydedilmiş simülasyonlar o modül kaldırılınca açılmaz (modül adı değişti); yeniden menüden açılır. **Sıfır hücre ve rapor cümleleri** (hesap makinesi 3.4.1 denetimiyle birlikte, Haldun Akoğlu kararı; ayrıntı `calculator/DURUM.md`): Risk Ölçütleri'nde 0,5 düzeltmesi RR'ye yalnız olay hücrelerinden biri (a ya da c) sıfırsa, OR'ye herhangi bir hücre sıfırsa eklenir (10 / 0 / 5 / 5'te RR artık 2,00); düzeltilmiş RR / OR için "kat" cümlesi yerine güvenilir olmadığını söyleyen cümle; Wald risk farkı aralığı ±1'e kırpılır; yorum cümlesi raporlanan testin p'sine bağlı (α = 1 − güven düzeyi), güven aralığı sınırda farklı düşerse ayrıca not. Tanısal Test'te belirtilen prevalanstaki PPD / NPD'nin nokta tahmini, test sonrası olasılıklar ve Fagan çizimi düzeltmesiz duyarlılık ve özgüllükten (özgüllük %100 iken PPD %100); LR ve DOR tablosu 0,5 kuralıyla kalır. `akmRiskMeasures` (`rrCorrected`, `orCorrected`) ve `akmDiagMetrics` (`lrpRaw`, `lrnRaw`); sözlüğe 9 metin. **Hesap denetimi düzeltmeleri** (`DENETIM_20261217.md` A–D, referans karşılaştırmaları `tests/validate_utils.R` sonunda): sabit grupta ya da sabit eşleştirilmiş farkta çökme yok (Levene "hesaplanamadı", değişkenliği olmayan veride sıralama testi, Welch duyarlılık satırı boş); ana test hesaplanamazsa rapor bunu söyler; Hodges-Lehmann kestirimi tanımına göre (bağımsızda ikili farkların, eşleştirilmişte Walsh ortalamalarının medyanı; DescTools ile aynı), Tablo 1'de de; eşit trimmed ortalamada Yuen GA'sı; aşırı değere bakılmadıysa rapor "aşırı değer yoktu" demez; "ortalama (SS) olarak sunun" sunum kuralına göre; eşleştirilmiş ordinal ölçümler ortak kategori sırasıyla puanlanır; 3×3 ve üstünde McNemar-Bowker (boş çiftler dışarıda); tek değerli değişkende İlişki reddeder; % farkı GA'sı grafikte de Newcombe; φ / V p'si ve ikili karşılaştırmalar küçük beklenende Fisher (karşılaştırma paneliyle aynı kural); Spearman / Kendall küçük n'de kesin p; Fisher 2×2 OR'si olay düzeyine göre yönlü örneklem OR'si; Cochran Q değişim yoksa 0; kappa GA genişliği seçeneği uygulanır, puanlayıcı kategorileri ortak sırada, Light kappa düzeltmesiz; hedef duyarlılık / özgüllükte baskın eşik ve hedefe ulaşılamazsa not; Bland-Altman uyum sınırı hep ±1,96 SS, sabit farkta ve yüzde modunda ortalama 0'da çökme yok; DeLong SE = 0 ise ayrı not; eşik değer bütün basamaklarıyla; "Optimal cut-off" → "Selected cut-off"; Tablo 1 trend testleri doğal grup sırasıyla, ikili değişkende Cochran-Armitage N·r² (DescTools ile aynı); Örneklem'de yüzde ve ondalıklar değere göre, ANOVA / ki-karede "Hipotez" satırı yok, kesinlik eğrisinde sonlu evren düzeltmesi, iki oran güç eğrisi süreklilik düzeltmesiyle, 10 milyonu aşan n'de açıklayıcı mesaj. Risk Ölçütleri'nde olay hiç yoksa ya da herkesteyse RR ve OR hesaplanmaz (not ve rapor cümlesi; risk farkı kalır), Wilson aralığı x = 0'da tam 0'dan başlar, fark 0'da "Risk farkı" etiketi; Tanısal Test'te belirtilen prevalans özet tablo notunda ve yöntem cümlesinde, test sonrası tabloda örneklem prevalansıyla uyuşmazlık notu, ikiden çok düzeyli referans / indeks test için birleştirme notu. Bland-Altman'da kabul edilebilir fark kararı uyum sınırlarının GA dış sınırlarıyla, üç sonuçlu (yerine kullanılabilir / bu örneklemle gösterilemedi / kullanılamaz), nota ve rapora gerekçe cümlesi (Haldun Akoğlu kararı; hesap makinesiyle aynı); Tanısal Test'te sıfır hücre notuna Haldane–Anscombe düzeltmesinin nedeni. Ortak tahmin yardımcıları `R/00-estim.R`; sözlüğe 36 metin. **jamovi kütüphanesine hazırlık:** iki örnek veri seti `data/` içinde ve `0000.yaml` `datasets` altında (jamovi ▸ Aç ▸ Veri Kütüphanesi ▸ Akamedika): `akamedika_cohort` (160 hasta; Tablo 1, karşılaştırma, korelasyon, risk) ve `akamedika_diagnostic` (120 olgu; tanısal test, ROC, kappa, ICC, Bland-Altman). İkisi de sabit tohumla benzetimle üretildi (`tools/make_datasets.R`), gerçek hasta verisi değil. Kodun kullandığı `MASS` `DESCRIPTION` Imports'a eklendi.
- **0.4.40** (1 Kasım 2026): Yöntem revizyonu (Haldun Akoğlu onayıyla). İkili karşılaştırmalarda varsayılan düzeltme Holm; 2×2 ki-kare Yates süreklilik düzeltmeli (karşılaştırma, Tablo 1 ve Risk Ölçütleri'nde aynı; Cramér V / Phi düzeltmesiz χ²'den); tekrarlı ölçümler ANOVA'sında ε < 0,75 ise Greenhouse-Geisser, değilse Huynh-Feldt; aşırı değer yalnız Tukey 3×İKA (modifiye Z kaldırıldı; eski kayıtlı analizlerde de Tukey uygulanır); aykırı değer listesinde Z ve modifiye Z yerine kutu kenarına uzaklık (İKA cinsinden; İKA = 0 ise boş ve notlu); çeyrek ve yüzdelikler doğrusal enterpolasyon (tip 7); n ≥ 30 ve anlamlı SW'de negatif olamayan değişkenler için ortalama ≥ 2 SS ölçütü (Altman ve Bland 1996); randomize çalışmada Tablo 1 p değerleri yalnız bilgi için. Aynı 2×2 tablo her panelde aynı p'yi verir: φ korelasyonunun p'si ve ikili 2×2 post-hoc da Yates'li. Eski sürümle kaydedilmiş analizler açılır (eski aşırı değer ayarları "Tukey 3×İKA (önceki sürümden kalan ayar)" olarak görünür, kayıtlı Bonferroni korunur). Tanımlayıcılar'da aşırı değer sayısı, aykırı değer listesi ve kutu-çizgi seçilen çeyrek yöntemini (tip 7 / SPSS) birlikte kullanır; Altman-Bland ölçütünde "negatif olamaz" kararı değişkenin tamamına göre verilir. Randomize çalışmada Tablo 1 anlamlılık cümlesi kurmaz; p sütunu kapalıysa eski CONSORT notu kullanılır. Yöntem ve sonuç cümleleri, test adları, menü yolları ve dipnotlar buna göre; `tools/gen_secim_yaml.py` yeni kurallarla; regresyon testleri `tests/validate_utils.R`'da (123 kontrol).
- **0.4.39** (1 Kasım 2026): Hazırlayan Haldun Akoğlu (yazar ve sorumlu), Akamedika adıyla birlikte (`0000.yaml`, `DESCRIPTION`), sorumlu e-postası haldunakoglu@akamedika.com; jamovi kütüphanesi için açık depo (github.com/drhaldun/akamedika-jamovi) ve `tools/publish.sh`.
- **0.4.38** (1 Kasım 2026): Türkçede "OO" kısaltması kaldırıldı: odds oranı **OR**, olabilirlik oranları **LR+ / LR−**; gözlemsel veride nedensel olmayan risk cümleleri ("Maruz kalanlarda risk … kat daha yüksekti"); kappa köşegen cümlesi ek almadan ("{n}/{N} vaka"); "odds'u" yazımı; Türkçe metinlerde ondalık virgül (0,5); Risk Hesaplayıcı'da "maruz kalanlar / maruz kalmayanlar"; kayıp payı, oran ve NNT yuvarlamasında kayan nokta hatası düzeltildi (`akmCeil`: n = 21, %30 kayıp → 30, 31 değil; risk %30 ve %20 → NNT 10, 11 değil).
