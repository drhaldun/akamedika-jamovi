# Akamedika — jamovi modülü

Hazırlayan: **Haldun Akoğlu** · Akamedika

> **Akamedika Medical Statistics** is a jamovi module prepared by Haldun Akoğlu for the
> Akamedika medical statistics courses: descriptives and Table 1, sample size, test
> selection and analysis following the course decision rules, correlation, risk measures
> (RR, OR, NNT/NNH), agreement (kappa, ICC, Bland-Altman), diagnostic accuracy and ROC,
> with reporting suggestions, and interactive teaching simulations (*Akamedika Learn*
> menu). All output is available in English and Turkish (the
> *Results language* option). Licence: GPL (>= 2). Maintainer: haldunakoglu@akamedika.com.

Akamedika kursları için hazırlanmış, **Türkçe dil desteğine sahip** jamovi modülü.
jamovi'nin dili Türkçe olduğunda tüm menüler, seçenekler, tablolar ve rapor
cümleleri Türkçe görünür; diğer dillerde İngilizce çalışır.

Hedef sürüm: **jamovi 28.13** (R 4.6, jmvcore 28.3, ggplot2 4). jamovi 2.7 ile de derlenir.

## Analizler (menü: **Akamedika**)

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

Her analizde **Sonuç dili / Results language** seçeneği vardır (jamovi / Türkçe / English):
tablolar, notlar, raporlar ve grafikler seçilen dilde üretilir. Seçenek paneli jamovi'nin
kendi dilini izler.

### Karşılaştırma ve ilişki analizlerinde çıktılar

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

### Raporlama kuralları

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

### Karar kuralları (klinik araştırma için)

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
- **Bağımlı ölçümler:** eşleştirilmiş t (farkların normalliği) / Wilcoxon;
  rmANOVA (ε < 0,75 ise Greenhouse-Geisser, değilse Huynh-Feldt; Girden 1992) + Holm /
  Friedman + Dunn. Eksik veride MMRM uyarısı.
- **Tablo 1, randomize çalışma:** p değerleri yalnız bilgi için gösterilir (CONSORT başlangıç
  farklarının anlamlılık testini önermez); dengesizlik SMD ile değerlendirilir.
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

## Öğretim simülasyonları (menü: **Akamedika Learn**)

Kavram öğretmek için etkileşimli simülasyonlar; veri gerekmez. 0.4.41'e kadar ayrı
`akamedikalearn` modülüydü (`~/claude/jamovi-plugins/akamedikalearn`, artık arşiv);
17 Aralık 2026'dan beri bu modülün içinde, jamovi'de ayrı **Akamedika Learn** menüsünde.

| Analiz | Ne yapar |
|---|---|
| **Örnekleme Dağılımı: SH ve GA** (`ornekdagilim`) | RVLS / onlinestatbook "Sampling Distributions"tan genişletildi. Evren: normal, sağa/sola çarpık, düzgün, iki tepeli veya ikili (oran); μ, σ (veya p). Animasyonlu örneklem ve SH/GA hesabı adım adım; örnekleme dağılımı (+5 … +10 000 örneklem, otomatik), gözlenen ve kuramsal SH (σ/√n), "gerçek değer ± z·SH" bandı; son 40 GA ve birikimli kapsama; SH–n eğrisi (√n kuralı). İstatistik: ortalama (t/z), medyan (sıra istatistikleri), oran (Wald/Wilson). Sonuç panelinde n değiştirme ve yakınlaştırma, kuramsal değerler tablosu, öğretim notları ve alıştırmalar. |
| **t Testi ve ANOVA'nın Robustluğu** (`saglamlik`) | RVLS / onlinestatbook "Robustness of t test and ANOVA"dan. İki ya da üç evren (normal, hafif/belirgin çarpık, kalın kuyruklu, %5 aykırı değerli, düzgün; her grupta n ve SS); her deney Student t / klasik ANOVA, Welch ve Mann-Whitney / Kruskal-Wallis ile analiz edilir. Son deney (noktalar, ortalama ± SS, p ve karar), yanlış alarm oranı ya da güç (Bradley bandı 0,5α–1,5α, %95 GA), p değerlerinin dağılımı, altı hazır senaryo, yorum kutusu, Akamedika karar kurallarına bağlanan notlar ve alıştırmalar. |

Simülasyonlar `inst/learn/` altındaki JavaScript dosyalarıdır (`stats.js`, `ui.js`,
`sampling.js`, `robust.js`; yardımcılar `R/00-learn.R`). jamovi'ye bağımlı değildir:
`AkmLearn.sampling(element, config)` herhangi bir web sayfasında da çalışır. Analiz bu
dosyaları yapılandırmasıyla (kritik değerler, çevrilmiş metinler) birlikte Html sonucunun
içine gömer; jamovi Html sonuçlarındaki satır içi betikleri çalıştırır. Tarayıcıdaki p
değerleri (t, Welch, Mann-Whitney, ANOVA, Welch ANOVA, Kruskal-Wallis) R ile birebir aynıdır.

## Kurulum

jamovi kütüphanesine kabul edildikten sonra: jamovi ▸ Modüller ▸ jamovi kütüphanesi ▸ Akamedika.

Hazır paket (kütüphane dışı dağıtım): dört `.jmo` ve `KURULUM.txt` içeren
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

### Kaynak ve açık depo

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

## Çeviri iş akışı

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

## Testler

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

## Yol haritası

- Sağkalım: Kaplan-Meier, log-rank, Cox (kursta jsurvival)
- EZStatistics dalları: tek grup testleri, başlangıç ölçümüne göre ANCOVA, eşdeğerlik / aşağı olmama
- Akamedika Learn (onlinestatbook simülasyonlarından): bağımlı ve bağımsız gruplar, ortalamaya
  gerileme, 2×2 ve ki-kare, etki büyüklüğü ve güç, korelasyon ve regresyon, tanımlayıcılar,
  ANOVA'da varyansın bölünmesi

## Sürüm notları

### Yayımlanmamış

Sonraki sürüme girecek değişiklikler buraya yazılır; sürüm numarasını analiz rolü açar
(`jamovi/CLAUDE.md` "Roller").

- Denetimin kalan maddeleri (`DENETIM_20261217.md` A10, C16–18, D9, D10): Games-Howell'de düzeltilmemiş p sütunu gizli ve nedeni notta; kappa SE = 0 iken GA boş, hesaplanamayan kappa (tek kategori) için tablo boş ve rapor cümlesi; Bland-Altman'da çift sayısı notu; Tablo 1'de ordinal SMD kategoriler üzerinden Yang-Dalton (tableone ile aynı); varyans homojenliğinde bir grup sabitse oran ∞. Sözlüğe 6 metin.
- Çeviri sözlüğü ikiye ayrıldı: `tools/i18n/tr.json` (analizler, 1688 anahtar) ve `tools/i18n/tr-learn.json` (Learn, 221 anahtar); `fill_po.py` ikisini birleştirir, `tr.po` değişmedi.

### Sürümler

- **0.4.41** (17 Aralık 2026): Akamedika Learn bu modüle katıldı (Haldun Akoğlu kararı: tek modül). Ayrı **Akamedika Learn** menüsünde iki öğretim simülasyonu: Örnekleme Dağılımı: SH ve GA; t Testi ve ANOVA'nın Robustluğu. Kod `R/00-learn.R`, `R/ornekdagilim.b.R`, `R/saglamlik.b.R`, `inst/learn/*.js`; çeviriler `tools/i18n/tr.json`'a eklendi (196 metin, var olanlarla çakışma yok); testler `tests/learn_stats_check.R` (124 karşılaştırma) ve `tests/learn_preview.R`. `DESCRIPTION`'a `jsonlite` eklendi (jmvcore ile her jamovi sürümünde gelir). Denetim düzeltmeleri (Learn, `DENETIM_20261217.md` E1–E12): ikili evrende notlardaki SH √(p(1−p)/n) ile; medyan GA'sında beklenen kapsama binom kesin değeri (ör. n = 10'da %97,9; n çok küçükse aralık gerçek düzeyiyle etiketlenir), n < 10'da medyan bandı için büyük n yaklaşımı notu; kuramsal değerler tablosunda evren medyanı ve şekle göre medyan SH'si (1 / (2·f(M)·√n)); beklenen örneklem oranları [0, 1]'e kırpılır; Wilson cümlesi düzeltildi; robustlukta çarpık evren ve farklı SS'de medyanlar farklı olduğundan sıralama testinin anlamlı sonucu yanlış alarm sayılmaz (Bradley yargısı dışında); üç grupta "eşit n, farklı varyans" metni; uygulanabilir alıştırma; Bradley bandı küçük α'da doğru ondalıkla; %57 gibi düzeyler; %75 / %87,5'te sıra istatistiği sınırı. Robustlukta açıklama kutusu en az max(200, 10/α) deneyden sonra karar verir (α = 0,001'de 10 000) ve oran bandın dışındayken simülasyon oranının %95 GA'sı banda değiyorsa "liberal / tutucu" yerine "sınırda, deney ekleyin" der (turuncu çubuk); küçük α'da oranlar iki ondalıkla. İki simülasyonda her panelin başlığı altında "Bu panel ne gösteriyor?" açıklaması var (genel kullanıcı için düz dille, açık başlar, tıklayınca kapanır); ayar panelinde Görünüm › "Panel açıklamaları" ile tümü kapatılır. Ayrı `akamedikalearn` modülüyle kaydedilmiş simülasyonlar o modül kaldırılınca açılmaz (modül adı değişti); yeniden menüden açılır. **Sıfır hücre ve rapor cümleleri** (hesap makinesi 3.4.1 denetimiyle birlikte, Haldun Akoğlu kararı; ayrıntı `calculator/DURUM.md`): Risk Ölçütleri'nde 0,5 düzeltmesi RR'ye yalnız olay hücrelerinden biri (a ya da c) sıfırsa, OR'ye herhangi bir hücre sıfırsa eklenir (10 / 0 / 5 / 5'te RR artık 2,00); düzeltilmiş RR / OR için "kat" cümlesi yerine güvenilir olmadığını söyleyen cümle; Wald risk farkı aralığı ±1'e kırpılır; yorum cümlesi raporlanan testin p'sine bağlı (α = 1 − güven düzeyi), güven aralığı sınırda farklı düşerse ayrıca not. Tanısal Test'te belirtilen prevalanstaki PPD / NPD'nin nokta tahmini, test sonrası olasılıklar ve Fagan çizimi düzeltmesiz duyarlılık ve özgüllükten (özgüllük %100 iken PPD %100); LR ve DOR tablosu 0,5 kuralıyla kalır. `akmRiskMeasures` (`rrCorrected`, `orCorrected`) ve `akmDiagMetrics` (`lrpRaw`, `lrnRaw`); sözlüğe 9 metin. **Hesap denetimi düzeltmeleri** (`DENETIM_20261217.md` A–D, referans karşılaştırmaları `tests/validate_utils.R` sonunda): sabit grupta ya da sabit eşleştirilmiş farkta çökme yok (Levene "hesaplanamadı", değişkenliği olmayan veride sıralama testi, Welch duyarlılık satırı boş); ana test hesaplanamazsa rapor bunu söyler; Hodges-Lehmann kestirimi tanımına göre (bağımsızda ikili farkların, eşleştirilmişte Walsh ortalamalarının medyanı; DescTools ile aynı), Tablo 1'de de; eşit trimmed ortalamada Yuen GA'sı; aşırı değere bakılmadıysa rapor "aşırı değer yoktu" demez; "ortalama (SS) olarak sunun" sunum kuralına göre; eşleştirilmiş ordinal ölçümler ortak kategori sırasıyla puanlanır; 3×3 ve üstünde McNemar-Bowker (boş çiftler dışarıda); tek değerli değişkende İlişki reddeder; % farkı GA'sı grafikte de Newcombe; φ / V p'si ve ikili karşılaştırmalar küçük beklenende Fisher (karşılaştırma paneliyle aynı kural); Spearman / Kendall küçük n'de kesin p; Fisher 2×2 OR'si olay düzeyine göre yönlü örneklem OR'si; Cochran Q değişim yoksa 0; kappa GA genişliği seçeneği uygulanır, puanlayıcı kategorileri ortak sırada, Light kappa düzeltmesiz; hedef duyarlılık / özgüllükte baskın eşik ve hedefe ulaşılamazsa not; Bland-Altman uyum sınırı hep ±1,96 SS, sabit farkta ve yüzde modunda ortalama 0'da çökme yok; DeLong SE = 0 ise ayrı not; eşik değer bütün basamaklarıyla; "Optimal cut-off" → "Selected cut-off"; Tablo 1 trend testleri doğal grup sırasıyla, ikili değişkende Cochran-Armitage N·r² (DescTools ile aynı); Örneklem'de yüzde ve ondalıklar değere göre, ANOVA / ki-karede "Hipotez" satırı yok, kesinlik eğrisinde sonlu evren düzeltmesi, iki oran güç eğrisi süreklilik düzeltmesiyle, 10 milyonu aşan n'de açıklayıcı mesaj. Risk Ölçütleri'nde olay hiç yoksa ya da herkesteyse RR ve OR hesaplanmaz (not ve rapor cümlesi; risk farkı kalır), Wilson aralığı x = 0'da tam 0'dan başlar, fark 0'da "Risk farkı" etiketi; Tanısal Test'te belirtilen prevalans özet tablo notunda ve yöntem cümlesinde, test sonrası tabloda örneklem prevalansıyla uyuşmazlık notu, ikiden çok düzeyli referans / indeks test için birleştirme notu. Bland-Altman'da kabul edilebilir fark kararı uyum sınırlarının GA dış sınırlarıyla, üç sonuçlu (yerine kullanılabilir / bu örneklemle gösterilemedi / kullanılamaz), nota ve rapora gerekçe cümlesi (Haldun Akoğlu kararı; hesap makinesiyle aynı); Tanısal Test'te sıfır hücre notuna Haldane–Anscombe düzeltmesinin nedeni. Ortak tahmin yardımcıları `R/00-estim.R`; sözlüğe 36 metin. **jamovi kütüphanesine hazırlık:** iki örnek veri seti `data/` içinde ve `0000.yaml` `datasets` altında (jamovi ▸ Aç ▸ Veri Kütüphanesi ▸ Akamedika): `akamedika_cohort` (160 hasta; Tablo 1, karşılaştırma, korelasyon, risk) ve `akamedika_diagnostic` (120 olgu; tanısal test, ROC, kappa, ICC, Bland-Altman). İkisi de sabit tohumla benzetimle üretildi (`tools/make_datasets.R`), gerçek hasta verisi değil. Kodun kullandığı `MASS` `DESCRIPTION` Imports'a eklendi.
- **0.4.40** (1 Kasım 2026): Yöntem revizyonu (Haldun Akoğlu onayıyla). İkili karşılaştırmalarda varsayılan düzeltme Holm; 2×2 ki-kare Yates süreklilik düzeltmeli (karşılaştırma, Tablo 1 ve Risk Ölçütleri'nde aynı; Cramér V / Phi düzeltmesiz χ²'den); tekrarlı ölçümler ANOVA'sında ε < 0,75 ise Greenhouse-Geisser, değilse Huynh-Feldt; aşırı değer yalnız Tukey 3×İKA (modifiye Z kaldırıldı; eski kayıtlı analizlerde de Tukey uygulanır); aykırı değer listesinde Z ve modifiye Z yerine kutu kenarına uzaklık (İKA cinsinden; İKA = 0 ise boş ve notlu); çeyrek ve yüzdelikler doğrusal enterpolasyon (tip 7); n ≥ 30 ve anlamlı SW'de negatif olamayan değişkenler için ortalama ≥ 2 SS ölçütü (Altman ve Bland 1996); randomize çalışmada Tablo 1 p değerleri yalnız bilgi için. Aynı 2×2 tablo her panelde aynı p'yi verir: φ korelasyonunun p'si ve ikili 2×2 post-hoc da Yates'li. Eski sürümle kaydedilmiş analizler açılır (eski aşırı değer ayarları "Tukey 3×İKA (önceki sürümden kalan ayar)" olarak görünür, kayıtlı Bonferroni korunur). Tanımlayıcılar'da aşırı değer sayısı, aykırı değer listesi ve kutu-çizgi seçilen çeyrek yöntemini (tip 7 / SPSS) birlikte kullanır; Altman-Bland ölçütünde "negatif olamaz" kararı değişkenin tamamına göre verilir. Randomize çalışmada Tablo 1 anlamlılık cümlesi kurmaz; p sütunu kapalıysa eski CONSORT notu kullanılır. Yöntem ve sonuç cümleleri, test adları, menü yolları ve dipnotlar buna göre; `tools/gen_secim_yaml.py` yeni kurallarla; regresyon testleri `tests/validate_utils.R`'da (123 kontrol).
- **0.4.39** (1 Kasım 2026): Hazırlayan Haldun Akoğlu (yazar ve sorumlu), Akamedika adıyla birlikte (`0000.yaml`, `DESCRIPTION`), sorumlu e-postası haldunakoglu@akamedika.com; jamovi kütüphanesi için açık depo (github.com/drhaldun/akamedika-jamovi) ve `tools/publish.sh`.
- **0.4.38** (1 Kasım 2026): Türkçede "OO" kısaltması kaldırıldı: odds oranı **OR**, olabilirlik oranları **LR+ / LR−**; gözlemsel veride nedensel olmayan risk cümleleri ("Maruz kalanlarda risk … kat daha yüksekti"); kappa köşegen cümlesi ek almadan ("{n}/{N} vaka"); "odds'u" yazımı; Türkçe metinlerde ondalık virgül (0,5); Risk Hesaplayıcı'da "maruz kalanlar / maruz kalmayanlar"; kayıp payı, oran ve NNT yuvarlamasında kayan nokta hatası düzeltildi (`akmCeil`: n = 21, %30 kayıp → 30, 31 değil; risk %30 ve %20 → NNT 10, 11 değil).
