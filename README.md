# Akamedika — jamovi modülü

Hazırlayan: **Haldun Akoğlu** · Akamedika

> **Akamedika Medical Statistics** is a jamovi module prepared by Haldun Akoğlu for the
> Akamedika medical statistics courses: descriptives and Table 1, sample size, test
> selection and analysis following the course decision rules, correlation, risk measures
> (RR, OR, NNT/NNH), agreement (kappa, ICC, Bland-Altman), diagnostic accuracy and ROC,
> with reporting suggestions. All output is available in English and Turkish (the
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
  sınırları, |Z| > 3 ve |modifiye Z| > 3,5; satır numarası, değer ve yön. Yoksa "Yok" yazar.
- **Grafik ayarları:** tüm veri noktaları, eksenin sıfırdan başlaması, grafikte p değeri
  (iki grupta köprü, 3+ grupta anlamlı post-hoc çiftler), fark ve %95 GA (ortalama farkı,
  Hodges-Lehmann farkı veya oran farkı), X/Y eksen başlıkları, X etiket açısı (0°/45°/90°).

### Raporlama kuralları

- p değerleri tüm tablolarda `0.034` ve `<0.001` biçiminde; p < 0.05 kalın ve sarı fonda (`R/00-polish.R`, `inst/akamedika/akm.css`).
- Tanımlayıcı özetler verinin ondalık sayısının bir fazlasıyla; en küçük/en büyük kaydedildiği gibi.
- Sunum için normallik (akış şeması): SW p > 0.05 → normal; p ≤ 0.05 ve n < 30 → normal değil; p ≤ 0.05 ve n ≥ 30 → histogram / Q-Q (modül çarpıklık-basıklık ölçütünü kullanır, Kim 2013). Test seçimi ise "(normal VEYA n ≥ 30) VE aşırı değer yok" kuralını izler.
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
  rmANOVA (Greenhouse-Geisser) + Bonferroni / Friedman + Dunn. Eksik veride MMRM uyarısı.
- **Nominal:** 2×2'de herhangi bir beklenen değer < 5 → Fisher; daha büyük tablolarda
  hücrelerin > %20'si < 5 veya biri < 1 → Fisher-Freeman-Halton (kategori birleştirme uyarısı).
- **İlişki (EZStatistics):** iki sayısal ve normal → Pearson (doğrusallık uyarısı), değilse
  Spearman; sayısal + iki kategorili → normalse nokta-biserial, değilse Spearman;
  ordinal içeren ve bağlı değer varsa → Kendall tau-b; kategorik → Phi / Cramér V.

Kaynaklar: Zimmerman DW. A note on preliminary tests of equality of variances.
*Br J Math Stat Psychol* 2004;57:173–81. doi:10.1348/000711004849222 · Delacre M, Lakens D,
Leys C. Why psychologists should by default use Welch's t-test instead of Student's t-test.
*Int Rev Soc Psychol* 2017;30:92–101. doi:10.5334/irsp.82

Kurslarda ayrı modül gerektiren bazı bileşenler bu modülün içinde hazır gelir: Robust ANOVA
(walrus), modifiye Z-skoru ile aşırı değer (BSS / jYS), Friedman sonrası Dunn (Rj kodu),
ROC ve tanısal metrikler (DiagROC).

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

`tools/i18n/tr.json` (İngilizce → Türkçe sözlük) çevirilerin ana kaynağıdır;
`fill_po.py` eksik çevirileri listeler. R kodunda metinler `.('...')` ile işaretlenir;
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

## Yol haritası

- Sağkalım: Kaplan-Meier, log-rank, Cox (kursta jsurvival)
- EZStatistics dalları: tek grup testleri, başlangıç ölçümüne göre ANCOVA, eşdeğerlik / aşağı olmama

## Sürüm notları

- **0.4.39** (1 Kasım 2026): Hazırlayan Haldun Akoğlu (yazar ve sorumlu), Akamedika adıyla birlikte (`0000.yaml`, `DESCRIPTION`), sorumlu e-postası haldunakoglu@akamedika.com; jamovi kütüphanesi için açık depo (github.com/drhaldun/akamedika-jamovi) ve `tools/publish.sh`.
- **0.4.38** (1 Kasım 2026): Türkçede "OO" kısaltması kaldırıldı: odds oranı **OR**, olabilirlik oranları **LR+ / LR−**; gözlemsel veride nedensel olmayan risk cümleleri ("Maruz kalanlarda risk … kat daha yüksekti"); kappa köşegen cümlesi ek almadan ("{n}/{N} vaka"); "odds'u" yazımı; Türkçe metinlerde ondalık virgül (0,5); Risk Hesaplayıcı'da "maruz kalanlar / maruz kalmayanlar"; kayıp payı, oran ve NNT yuvarlamasında kayan nokta hatası düzeltildi (`akmCeil`: n = 21, %30 kayıp → 30, 31 değil; risk %30 ve %20 → NNT 10, 11 değil).
