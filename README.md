# CAfA — Conditional Analysis for All

<img src="inst/www/cafa-logo.png" align="right" width="135" alt="CAfA logosu" />

**Sürüm:** 0.5 · **Lisans:** GPL-3 · **Geliştirici:** Abdullah Faruk KILIÇ

## Projenin amacı

CAfA, aracılık (mediation), düzenleyicilik (moderation) ve koşullu aracılık
analizleri için Türkçe/İngilizce bir **R/Shiny** uygulamasıdır.

- Modeli tuvale çizerek kurarsınız (PROCESS makrosu gerekmez).
- **Gözlenen değişkenler** için yerleşik OLS + bootstrap yol analizi,
- **Gizil değişkenler** için lavaan ile tam gizil SEM kullanılır.
- Serbest tuval 1–5 X ve 1–5 Y destekler. Gizil SEM’de her faktör en az üç
  farklı madde gerektirir. İki X veya iki Y arasındaki kovaryansı kestirmek için
  ↔ kullanılır. Çizilmeyen çiftler sıfıra sabitlenir. Y çiftlerinde bu, modelin
  açıkladığı kısım çıkarıldıktan sonraki artık kovaryanstır.
- Sonuçlarda katsayılı yol diyagramı, bootstrap güven aralıkları,
  Johnson–Neyman bölgeleri, özet bulgular ve Word/SVG/R dışa aktarma vardır.

## Kullanılan R paketleri

Kod tabanı (`R/` ve `inst/` altındaki tüm `.R` dosyaları) tarandı.
Paketler `library()` / `require()` / `requireNamespace()` ile ya da `paket::`
biçiminde çağrılıyor.

### Zorunlu bağımlılıklar (`DESCRIPTION` → Imports)

| Paket | Ne için |
|---|---|
| **shiny** | Web arayüzü |
| **bslib** | Bootstrap 5 teması |
| **htmltools** | HTML kaçış / etiketler |
| **lavaan** | Gizil SEM kestirimi |
| **jsonlite** | Tuval / proje JSON |
| **readxl** | Excel (.xls / .xlsx) okuma |
| **haven** | SPSS (.sav) okuma |
| **glue** | Özet bulgular metinleri |
| **officer** | Word (.docx) raporu |
| **flextable** | Word tabloları |
| **stats** | Regresyon, dağılımlar, yardımcılar |
| **utils** | Dosya / veri yardımcıları |
| **graphics** | Tanı ve moderasyon grafikleri |
| **parallel** | Bootstrap paralelleştirme |

### İsteğe bağlı (`DESCRIPTION` → Suggests)

| Paket | Ne için |
|---|---|
| **httr2** | Özet bulgular için isteğe bağlı ağ çağrıları |

### Kodda ayrıca kullanılan temel R paketleri

| Paket | Ne için |
|---|---|
| **tools** | Dosya uzantısı (`file_ext`) |

> Not: `base` paketleri (ör. `methods`) R kurulumunun parçasıdır; ayrıca
> yüklemeniz gerekmez. Masaüstü (Electron) kabuğu isteğe bağlıdır ve ayrı
> kurulum ister; tarayıcı/RStudio sürümü için zorunlu değildir.

## Windows masaüstü uygulaması

Windows x64 için **CAfA-Setup-0.5.0.exe** dosyasını çalıştırın. Kurulumdan
sonra CAfA'yı Başlat menüsünden veya masaüstü kısayolundan açabilirsiniz.
Yükleyici Electron, R ve gerekli R paketlerini içerir.

Kaynak koddan dağıtım hazırlamak için R bağımlılıklarını ve Electron çalışma
ortamını (`scripts/setup-desktop.ps1`) kurun. Ardından proje kökünde
`powershell -ExecutionPolicy Bypass -File scripts/build-desktop.ps1` çalıştırın.
Yükleyici `.build/installers/` altında oluşur.

## R paketi kurulumu ve çalıştırma

### 1) Gereksinimler

1. [R](https://cran.r-project.org/) **≥ 4.1** kurulu olsun (önerilen: güncel sürüm).
2. İsteğe bağlı ama kolay: [RStudio](https://docs.posit.co/ide/user/download.html#rstudio-desktop).
3. Bu proje klasörünü bilgisayarına kopyalasın (`CAfA` kök dizini).

### 2) Paketi kurma

R veya RStudio Console’da proje kök dizininde:

```r
# Bağımlılıkları CRAN’dan kur
install.packages(c(
  "lavaan", "shiny", "bslib", "htmltools", "readxl", "haven",
  "jsonlite", "officer", "flextable", "glue", "httr2"
))

# CAfA’yı kaynak klasörden kur
install.packages(".", repos = NULL, type = "source")
```

PowerShell / terminal kullanıyorsa proje klasöründe:

```powershell
& "C:\Program Files\R\R-4.6.1\bin\Rscript.exe" -e "install.packages(c('lavaan','shiny','bslib','htmltools','readxl','haven','jsonlite','officer','flextable','glue','httr2')); install.packages('.', repos=NULL, type='source')"
```

*(Rscript yolunu kendi R sürümüne göre düzeltmesi yeterli.)*

### 3) Uygulamayı başlatma

```r
library(CAfA)
run_app()
```

Tarayıcıda açılmasını istiyorsa:

```r
library(CAfA)
run_app(launch.browser = TRUE)
```

### 4) İlk kullanım (özet)

1. Dil seçin (Türkçe / English).
2. **Veri** sekmesinden CSV / TXT / Excel / SAV yükleyin (veya örnek modeli açın).
3. **Model kurucu**da değişkenleri tuvale ekleyip yolları çizin.
4. **Analizi çalıştır** → sonuçlar **İstatistiksel çıktı** ve **Özet bulgular**da görünür.

Üst çubuktaki **Tema** menüsünden Klasik, Akademik veya Koyu görünümü seçebilirsiniz.
Seçim sonraki oturumda hatırlanır. Word, SVG ve PNG çıktıları beyaz zemin kullanır.

### Sorun olursa

- `library(CAfA)` hata veriyorsa: kurulumu tekrarlayın; R sürümünün ≥ 4.1 olduğundan emin olun.
- Excel/SAV okunmuyorsa: `readxl` / `haven` kurulu mu kontrol edin.
- Word indirme çalışmıyorsa: `officer` ve `flextable` kurulu olmalı.

## Atıf

Kilic, A. F. (2026). *CAfA: Conditional Analysis for All* (Version 0.5) [R package].

Gizil modellerde lavaan için ayrıca: `citation("lavaan")`.
