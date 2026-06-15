# statystykaPL

**Pakiet R do rozwiazywania zadan ze statystyki matematycznej krok po kroku**

Pakiet `statystykaPL` pomaga studentom i praktykom rozwiazywac typowe zadania ze statystyki matematycznej, pokazujac pelne wyprowadzenie matematyczne — tak jak na kartce papieru. Obsluguje cztery glowne typy zadan:

| Typ zadania | Funkcja | Opis |
|---|---|---|
| Metoda Momentow (MM) | `rozwiaz_mm()` | Estymacja parametrow przez przyrownianie momentow teoretycznych do momentow z proby |
| Metoda Najwiekszej Wiarygodnosci (MNW) | `rozwiaz_mnw()` | Estymacja parametrow przez maksymalizacje funkcji wiarygodnosci |
| Przedzialy Ufnosci | `rozwiaz_przedzial_ufnosci()` | Wyznaczanie przedzialow ufnosci dla sredniej, wariancji i frakcji |
| Regresja Liniowa (MNK) | `rozwiaz_regresja()` | Estymacja parametrow prostej regresji metoda najmniejszych kwadratow |
| Rozpoznawanie zadania | `rozpoznaj_zadanie()` | Automatyczne rozpoznanie typu zadania na podstawie tresci |

## Instalacja

### Z GitHub

```r
# install.packages("remotes")
remotes::install_github("TWOJ_LOGIN/statystykaPL")
```

### Z R-universe

```r
install.packages("statystykaPL",
  repos = c("https://TWOJ_LOGIN.r-universe.dev", "https://cloud.r-project.org"))
```

## Przykladowe uzycie

### Rozpoznawanie typu zadania

```r
library(statystykaPL)

rozpoznaj_zadanie("Korzystajac z metody momentow wyznaczyc estymator parametru lambda.")
# [1] "Metoda Momentow (MM)"

rozpoznaj_zadanie("Wyznaczyc estymator NW dla parametru theta w rozkladzie Poissona.")
# [1] "Metoda Najwiekszej Wiarygodnosci (MNW)"
```

### Metoda Momentow — rozklad Bernoulli'ego b(k, p)

Zadanie: Niech (X1, ..., Xn) bedzie proba z rozkladu b(k, p), gdzie k i p sa nieznanymi parametrami. Wyznaczyc estymatory.

```r
rozwiaz_mm("bernoulli", c("k", "p"))
```

Wynik (krok po kroku):
```
Rozwiazanie metoda momentow (MM) dla rozkladu: bernoulli
Zadanie: Estymacja (k, p) w rozkladzie b(k, p).
Krok 1: Wyznaczamy pierwsze dwa momenty teoretyczne.
E(X) = k * p
E(X^2) = Var(X) + (E(X))^2 = k*p*(1-p) + (k*p)^2
Krok 2: Przyrownujemy do momentow z proby m1 i m2.
m1 = (1/n) * sum(X_i)
m2 = (1/n) * sum(X_i^2)
Krok 3: Rozwiazujemy uklad rownan:
...
Estymator p: p_hat = (m1 + m1^2 - m2) / m1
Estymator k: k_hat = m1^2 / (m1 + m1^2 - m2)
```

### Metoda Momentow — rozklad Gamma G(lambda, alpha)

Zadanie: Proba z rozkladu Gamma(lambda, alpha), alpha znane. Wyznaczyc estymator lambda.

```r
rozwiaz_mm("gamma", "lambda")
```

### Metoda Momentow — rozklad jednostajny U(-theta, theta)

Zadanie: Proba z rozkladu U(-theta, theta). Wyznaczyc estymator theta.

```r
rozwiaz_mm("jednostajny", "theta")
```

### Metoda Momentow — rozklad wykladniczy Exp(lambda)

Zadanie: Proba z rozkladu wykladniczego ze srednia 1/lambda. Wyznaczyc estymator lambda.

```r
rozwiaz_mm("wykladniczy", "lambda")
```

### Metoda Najwiekszej Wiarygodnosci — rozklad wykladniczy

Zadanie: Estymator NW dla lambda w rozkladzie Ex(lambda).

```r
rozwiaz_mnw("wykladniczy", "lambda")
```

### Metoda Najwiekszej Wiarygodnosci — rozklad Poissona

Zadanie: Estymator NW dla theta w rozkladzie Poi(theta).

```r
rozwiaz_mnw("poisson", "theta")
```

### Przedzial ufnosci dla sredniej (sigma znane)

```r
rozwiaz_przedzial_ufnosci("srednia", list(
  n = 16,
  srednia = 448.25,
  sigma = 70,
  poziom_ufnosci = 0.95,
  odchylenie_znane = TRUE
))
```

### Przedzial ufnosci dla sredniej (sigma nieznane, t-Studenta)

```r
dane_elfy <- c(8, 3, 5, 10, 15, 12, 13, 2, 1, 8, 9, 10, 14, 6, 11)
rozwiaz_przedzial_ufnosci("srednia", list(
  n = length(dane_elfy),
  srednia = mean(dane_elfy),
  S = sd(dane_elfy),
  poziom_ufnosci = 0.95,
  odchylenie_znane = FALSE
))
```

### Regresja liniowa (MNK)

Zadanie: Dane punkty (2,4), (4,3), (2.5, 0.5). Wyznaczyc parametry prostej regresji y = beta_0 + beta_1 * x.

```r
x <- c(2, 4, 2.5)
y <- c(4, 3, 0.5)
rozwiaz_regresja(x, y)
```

## Obslugiwane rozklady

| Rozklad | Metoda MM | Metoda MNW |
|---|---|---|
| Bernoulli b(k, p) | Tak (oba parametry) | - |
| Gamma G(lambda, alpha) | Tak (lambda, alpha znane) | Tak (lambda) |
| Jednostajny U(-theta, theta) | Tak (theta) | Tak (theta) |
| Wykladniczy Exp(lambda) | Tak (lambda) | Tak (lambda) |
| Poisson Poi(theta) | - | Tak (theta) |
| Normalny N(mu, sigma^2) | - | Tak (sigma, mu znane) |
| Pareto Pa(1, alpha) | - | Tak (alpha) |
| Geometryczny Geo(theta) | - | Tak (theta) |

## Licencja

MIT
