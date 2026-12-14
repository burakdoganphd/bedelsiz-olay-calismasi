# Borsa İstanbul'da bedelsiz bölünme günü: olay çalışması

Bu depo, "Borsa İstanbul'da Bedelsiz Sermaye Artırımlarında Bölünme Günü Etkisi: Bir Olay Çalışması" başlıklı kitap bölümünün R kodunu ve olay listesini içerir. Bölüm, Eğitim Yayınevi'nin *Finans Alanında Uluslararası Araştırmalar-VIII* kitabı için hazırlanmıştır; yayımlandığında künyesi buraya eklenecektir.

## İçerik

- `olay_calismasi.R`: bölümdeki bütün tabloları ve Şekil 1'in verisini üreten kod. Yalnızca temel R kullanır ve R 4.3 ile denenmiştir.
- `veri/olaylar_2024.csv`: 2024 yılında Borsa İstanbul'da gerçekleşen bedelsiz bölünmeler (olay listesi).
- `veri/sermaye_artirimlari_2022_2025.csv`: aynı şirketlerin diğer sermaye artırımları.

## Fiyat verisi

Fiyat verisi Matriks veri terminalinden alınmıştır. Lisanslı olduğu için bu depoda yer almaz. Kod şu dosyaları bekler:

- `veri/fiyat/<SEMBOL>.txt`: her pay için günlük fiyat dosyası. `DATE` (gg.aa.yyyy) ve `CLOSE` sütunları kullanılır. Kapanışlar sermaye artırımı ve temettüye göre düzeltilmiş olmalıdır.
- `veri/fiyat/XU100.txt` ve `veri/fiyat/XUTUM.txt`: piyasa endeksleri.

Dosyalar Matriks grafik penceresindeki Veri Aktar işleviyle alınabilir. Aynı veriye erişimi olan okuyucu sonuçları yeniden üretebilir.

## Çalıştırma

Çalışma klasörü depo klasörü olmalıdır:

```
Rscript olay_calismasi.R
```

Çıktılar `cikti/` klasörüne yazılır.

## Yapay zekâ kullanımı

Kod, yapay zekâ aracı Claude (Anthropic) kullanılarak yazılmıştır.

## Atıf

Bölüm yayımlanana kadar depo şöyle anılabilir:

Doğan, B. (2026). *Borsa İstanbul'da Bedelsiz Bölünme Günü Olay Çalışması: R Kodu ve Olay Listesi*. https://github.com/burakdoganphd/bedelsiz-olay-calismasi
