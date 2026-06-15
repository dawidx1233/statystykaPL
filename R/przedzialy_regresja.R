#' Rozwiaz zadanie z przedzialow ufnosci
#'
#' Wyznacza przedzial ufnosci dla wybranego parametru, pokazujac pelne
#' wyprowadzenie matematyczne krok po kroku.
#'
#' @param typ_parametru Typ parametru: "srednia", "wariancja", "frakcja"
#' @param dane Lista z danymi: n, srednia, S lub sigma, poziom_ufnosci (1-alpha),
#'   odchylenie_znane (TRUE/FALSE), p_hat (dla frakcji)
#' @return Niewidocznie zwraca wektor krokow (invisible), drukuje na konsoli
#' @importFrom stats qnorm qt qchisq
#' @export
rozwiaz_przedzial_ufnosci <- function(typ_parametru, dane) {
  kroki <- c()
  kroki <- c(kroki, paste("=== PRZEDZIAL UFNOSCI dla:", typ_parametru, "==="))
  
  if (typ_parametru == "srednia" && !is.null(dane$odchylenie_znane) && dane$odchylenie_znane) {
    # Model 1: sigma znane, rozklad normalny
    kroki <- c(kroki, "Model: Rozklad normalny N(mu, sigma^2), sigma znane.")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Statystyka testowa: Z = (X_bar - mu) / (sigma / sqrt(n)) ~ N(0, 1)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, paste("Dane: n =", dane$n, ", X_bar =", round(dane$srednia, 4),
                             ", sigma =", dane$sigma, ", 1-alpha =", dane$poziom_ufnosci))
    
    alpha <- 1 - dane$poziom_ufnosci
    u_alpha <- qnorm(1 - alpha/2)
    
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 1: Wyznaczamy wartosc krytyczna z rozkladu N(0,1).")
    kroki <- c(kroki, paste("  u_{1-alpha/2} = u_{", round(1 - alpha/2, 4), "} =", round(u_alpha, 4)))
    
    margines <- u_alpha * dane$sigma / sqrt(dane$n)
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 2: Obliczamy margines bledu.")
    kroki <- c(kroki, paste("  E = u_{1-alpha/2} * sigma / sqrt(n) =", round(u_alpha, 4), "*", dane$sigma, "/", round(sqrt(dane$n), 4), "=", round(margines, 4)))
    
    dolna <- dane$srednia - margines
    gorna <- dane$srednia + margines
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 3: Przedzial ufnosci na poziomie", paste0(dane$poziom_ufnosci * 100, "%:"))
    kroki <- c(kroki, paste("  [X_bar - E ; X_bar + E] = [", round(dolna, 4), ";", round(gorna, 4), "]"))
    
  } else if (typ_parametru == "srednia") {
    # Model 2: sigma nieznane, t-Studenta
    kroki <- c(kroki, "Model: Rozklad normalny N(mu, sigma^2), sigma nieznane.")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Statystyka testowa: T = (X_bar - mu) / (S / sqrt(n)) ~ t(n-1)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, paste("Dane: n =", dane$n, ", X_bar =", round(dane$srednia, 4),
                             ", S =", round(dane$S, 4), ", 1-alpha =", dane$poziom_ufnosci))
    
    alpha <- 1 - dane$poziom_ufnosci
    df <- dane$n - 1
    t_alpha <- qt(1 - alpha/2, df = df)
    
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 1: Wyznaczamy wartosc krytyczna z rozkladu t-Studenta.")
    kroki <- c(kroki, paste("  Stopnie swobody: df = n - 1 =", df))
    kroki <- c(kroki, paste("  t_{1-alpha/2, n-1} = t_{", round(1 - alpha/2, 4), ",", df, "} =", round(t_alpha, 4)))
    
    margines <- t_alpha * dane$S / sqrt(dane$n)
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 2: Obliczamy margines bledu.")
    kroki <- c(kroki, paste("  E = t_{1-alpha/2, n-1} * S / sqrt(n) =", round(t_alpha, 4), "*", round(dane$S, 4), "/", round(sqrt(dane$n), 4), "=", round(margines, 4)))
    
    dolna <- dane$srednia - margines
    gorna <- dane$srednia + margines
    kroki <- c(kroki, "")
    kroki <- c(kroki, paste("Krok 3: Przedzial ufnosci na poziomie", paste0(dane$poziom_ufnosci * 100, "%:")))
    kroki <- c(kroki, paste("  [X_bar - E ; X_bar + E] = [", round(dolna, 4), ";", round(gorna, 4), "]"))
    
  } else if (typ_parametru == "wariancja") {
    # Przedzial dla wariancji - chi-kwadrat
    kroki <- c(kroki, "Model: Rozklad normalny N(mu, sigma^2), mu nieznane.")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Statystyka testowa: (n-1)*S^2 / sigma^2 ~ chi^2(n-1)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, paste("Dane: n =", dane$n, ", S^2 =", round(dane$S2, 4), ", 1-alpha =", dane$poziom_ufnosci))
    
    alpha <- 1 - dane$poziom_ufnosci
    df <- dane$n - 1
    chi2_lower <- qchisq(alpha/2, df = df)
    chi2_upper <- qchisq(1 - alpha/2, df = df)
    
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 1: Wyznaczamy kwantyle rozkladu chi^2(n-1).")
    kroki <- c(kroki, paste("  Stopnie swobody: df = n - 1 =", df))
    kroki <- c(kroki, paste("  chi^2_{alpha/2, n-1} =", round(chi2_lower, 4)))
    kroki <- c(kroki, paste("  chi^2_{1-alpha/2, n-1} =", round(chi2_upper, 4)))
    
    dolna_var <- (dane$n - 1) * dane$S2 / chi2_upper
    gorna_var <- (dane$n - 1) * dane$S2 / chi2_lower
    
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 2: Przedzial ufnosci dla wariancji sigma^2:")
    kroki <- c(kroki, "  [(n-1)*S^2 / chi^2_{1-alpha/2} ; (n-1)*S^2 / chi^2_{alpha/2}]")
    kroki <- c(kroki, paste("  [", round(dolna_var, 4), ";", round(gorna_var, 4), "]"))
    
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 3: Przedzial ufnosci dla odchylenia standardowego sigma:")
    kroki <- c(kroki, paste("  [", round(sqrt(dolna_var), 4), ";", round(sqrt(gorna_var), 4), "]"))
    
  } else if (typ_parametru == "frakcja") {
    # Przedzial dla frakcji - normalny
    kroki <- c(kroki, "Model: Przedzial ufnosci dla frakcji (proporcji) p.")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Statystyka testowa: Z = (p_hat - p) / sqrt(p_hat*(1-p_hat)/n) ~ N(0,1) (asymptotycznie)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, paste("Dane: n =", dane$n, ", p_hat =", round(dane$p_hat, 4), ", 1-alpha =", dane$poziom_ufnosci))
    
    alpha <- 1 - dane$poziom_ufnosci
    u_alpha <- qnorm(1 - alpha/2)
    
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 1: Wartosc krytyczna z N(0,1).")
    kroki <- c(kroki, paste("  u_{1-alpha/2} =", round(u_alpha, 4)))
    
    margines <- u_alpha * sqrt(dane$p_hat * (1 - dane$p_hat) / dane$n)
    dolna <- dane$p_hat - margines
    gorna <- dane$p_hat + margines
    
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 2: Margines bledu.")
    kroki <- c(kroki, paste("  E = u_{1-alpha/2} * sqrt(p_hat*(1-p_hat)/n) =", round(margines, 4)))
    
    kroki <- c(kroki, "")
    kroki <- c(kroki, paste("Krok 3: Przedzial ufnosci na poziomie", paste0(dane$poziom_ufnosci * 100, "%:")))
    kroki <- c(kroki, paste("  [p_hat - E ; p_hat + E] = [", round(dolna, 4), ";", round(gorna, 4), "]"))
    
  } else {
    kroki <- c(kroki, "Rozwiazanie dla tego przypadku nie jest jeszcze zaimplementowane.")
  }
  
  cat(paste(kroki, collapse = "\n"))
  cat("\n")
  invisible(kroki)
}

#' Rozwiaz zadanie z regresji liniowej metoda najmniejszych kwadratow
#'
#' Wyznacza parametry prostej regresji y = beta_0 + beta_1 * x metoda MNK,
#' pokazujac pelne wyprowadzenie krok po kroku.
#'
#' @param x Wektor zmiennej objasniajacej (predyktora)
#' @param y Wektor zmiennej objasnianej (odpowiedzi)
#' @return Niewidocznie zwraca liste z wynikami (invisible), drukuje na konsoli
#' @export
rozwiaz_regresja <- function(x, y) {
  kroki <- c()
  kroki <- c(kroki, "=== REGRESJA LINIOWA - Metoda Najmniejszych Kwadratow (MNK) ===")
  kroki <- c(kroki, "Model: y = beta_0 + beta_1 * x")
  kroki <- c(kroki, "Cel: Minimalizacja S(beta_0, beta_1) = sum_{i=1}^n (y_i - beta_0 - beta_1*x_i)^2")
  kroki <- c(kroki, "")
  
  n <- length(x)
  sum_x <- sum(x)
  sum_y <- sum(y)
  sum_xy <- sum(x * y)
  sum_x2 <- sum(x^2)
  sum_y2 <- sum(y^2)
  x_bar <- mean(x)
  y_bar <- mean(y)
  
  kroki <- c(kroki, "Krok 1: Obliczenie sum pomocniczych:")
  kroki <- c(kroki, paste("  n =", n))
  kroki <- c(kroki, paste("  sum(x_i) =", sum_x))
  kroki <- c(kroki, paste("  sum(y_i) =", sum_y))
  kroki <- c(kroki, paste("  sum(x_i * y_i) =", sum_xy))
  kroki <- c(kroki, paste("  sum(x_i^2) =", sum_x2))
  kroki <- c(kroki, paste("  X_bar = sum(x_i)/n =", x_bar))
  kroki <- c(kroki, paste("  Y_bar = sum(y_i)/n =", y_bar))
  
  SS_xy <- sum_xy - n * x_bar * y_bar
  SS_xx <- sum_x2 - n * x_bar^2
  SS_yy <- sum_y2 - n * y_bar^2
  
  kroki <- c(kroki, "")
  kroki <- c(kroki, "Krok 2: Obliczenie sum kwadratow i iloczynow odchylen:")
  kroki <- c(kroki, "  S_xy = sum(x_i*y_i) - n*X_bar*Y_bar")
  kroki <- c(kroki, paste("       =", sum_xy, "-", n, "*", x_bar, "*", y_bar, "=", SS_xy))
  kroki <- c(kroki, "  S_xx = sum(x_i^2) - n*X_bar^2")
  kroki <- c(kroki, paste("       =", sum_x2, "-", n, "*", x_bar^2, "=", SS_xx))
  
  beta_1 <- SS_xy / SS_xx
  beta_0 <- y_bar - beta_1 * x_bar
  
  kroki <- c(kroki, "")
  kroki <- c(kroki, "Krok 3: Wyznaczenie estymatora beta_1 (wspolczynnik kierunkowy):")
  kroki <- c(kroki, "  beta_1_hat = S_xy / S_xx")
  kroki <- c(kroki, paste("             =", SS_xy, "/", SS_xx, "=", round(beta_1, 6)))
  
  kroki <- c(kroki, "")
  kroki <- c(kroki, "Krok 4: Wyznaczenie estymatora beta_0 (wyraz wolny):")
  kroki <- c(kroki, "  beta_0_hat = Y_bar - beta_1_hat * X_bar")
  kroki <- c(kroki, paste("             =", y_bar, "-", round(beta_1, 6), "*", x_bar, "=", round(beta_0, 6)))
  
  kroki <- c(kroki, "")
  kroki <- c(kroki, "Krok 5: Rownanie prostej regresji:")
  kroki <- c(kroki, paste("  y_hat =", round(beta_0, 4), "+", round(beta_1, 4), "* x"))
  
  # Residua
  y_hat <- beta_0 + beta_1 * x
  residua <- y - y_hat
  
  kroki <- c(kroki, "")
  kroki <- c(kroki, "Krok 6: Obliczenie residuow r_i = y_i - y_hat_i:")
  for (i in seq_along(x)) {
    kroki <- c(kroki, paste("  r_", i, " = y_", i, " - y_hat_", i, " =", y[i], "-", round(y_hat[i], 4), "=", round(residua[i], 4)))
  }
  kroki <- c(kroki, paste("  Suma residuow: sum(r_i) =", round(sum(residua), 10), "(powinna byc ~0)"))
  
  cat(paste(kroki, collapse = "\n"))
  cat("\n")
  invisible(list(beta_0 = beta_0, beta_1 = beta_1, residua = residua, y_hat = y_hat))
}
