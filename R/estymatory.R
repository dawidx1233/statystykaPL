#' Rozwiaz zadanie z Metody Momentow (MM)
#'
#' Wyznacza estymatory parametrow rozkladu metoda momentow,
#' pokazujac pelne wyprowadzenie matematyczne krok po kroku.
#'
#' @param rozklad Nazwa rozkladu: "bernoulli", "gamma", "jednostajny", "wykladniczy"
#' @param parametry Wektor nazw nieznanych parametrow, np. c("k", "p") lub "lambda"
#' @return Niewidocznie zwraca wektor krokow (invisible), drukuje na konsoli
#' @export
rozwiaz_mm <- function(rozklad, parametry) {
  kroki <- c()
  kroki <- c(kroki, paste("=== METODA MOMENTOW (MM) | Rozklad:", rozklad, "==="))
  
  if (rozklad == "bernoulli" && length(parametry) == 2 && "k" %in% parametry && "p" %in% parametry) {
    kroki <- c(kroki, "Zadanie: Estymacja (k, p) w rozkladzie b(k, p).")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 1: Wyznaczamy pierwsze dwa momenty teoretyczne.")
    kroki <- c(kroki, "  E(X) = k * p")
    kroki <- c(kroki, "  E(X^2) = Var(X) + [E(X)]^2 = k*p*(1-p) + (k*p)^2")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 2: Przyrownujemy do momentow z proby m1 i m2.")
    kroki <- c(kroki, "  m1 = (1/n) * sum(X_i)")
    kroki <- c(kroki, "  m2 = (1/n) * sum(X_i^2)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 3: Rozwiazujemy uklad rownan:")
    kroki <- c(kroki, "  k * p = m1                    ... (I)")
    kroki <- c(kroki, "  k*p*(1-p) + (k*p)^2 = m2      ... (II)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "  Z (I): k*p = m1, wiec (II) staje sie:")
    kroki <- c(kroki, "  m1*(1-p) + m1^2 = m2")
    kroki <- c(kroki, "  m1 - m1*p + m1^2 = m2")
    kroki <- c(kroki, "  m1*p = m1 + m1^2 - m2")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 4: Wyznaczamy estymatory:")
    kroki <- c(kroki, "  p_hat = (m1 + m1^2 - m2) / m1 = 1 + m1 - m2/m1")
    kroki <- c(kroki, "  k_hat = m1 / p_hat = m1^2 / (m1 + m1^2 - m2)")
    
  } else if (rozklad == "gamma" && length(parametry) == 1 && "lambda" %in% parametry) {
    kroki <- c(kroki, "Zadanie: Estymacja lambda w rozkladzie Gamma(lambda, alpha), alpha znane.")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 1: Moment teoretyczny pierwszego rzedu.")
    kroki <- c(kroki, "  E(X) = alpha / lambda")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 2: Moment z proby.")
    kroki <- c(kroki, "  m1 = X_bar = (1/n) * sum(X_i)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 3: Przyrownujemy moment teoretyczny do momentu z proby:")
    kroki <- c(kroki, "  alpha / lambda = X_bar")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 4: Wyznaczamy estymator lambda:")
    kroki <- c(kroki, "  lambda_hat = alpha / X_bar")
    
  } else if (rozklad == "jednostajny" && length(parametry) == 1 && "theta" %in% parametry) {
    kroki <- c(kroki, "Zadanie: Estymacja theta w rozkladzie U(-theta, theta).")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 1: Sprawdzamy pierwszy moment.")
    kroki <- c(kroki, "  E(X) = (-theta + theta)/2 = 0")
    kroki <- c(kroki, "  Pierwszy moment nie zalezy od theta => uzywamy drugiego momentu.")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 2: Drugi moment teoretyczny.")
    kroki <- c(kroki, "  E(X^2) = Var(X) + [E(X)]^2 = (2*theta)^2/12 + 0 = theta^2/3")
    kroki <- c(kroki, "  (Var(X) dla U(a,b) = (b-a)^2/12, tutaj b-a = 2*theta)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 3: Drugi moment z proby.")
    kroki <- c(kroki, "  m2 = (1/n) * sum(X_i^2)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 4: Przyrownujemy i wyznaczamy estymator:")
    kroki <- c(kroki, "  theta^2 / 3 = m2")
    kroki <- c(kroki, "  theta_hat = sqrt(3 * m2) = sqrt(3/n * sum(X_i^2))")
    
  } else if (rozklad == "wykladniczy" && length(parametry) == 1 && "lambda" %in% parametry) {
    kroki <- c(kroki, "Zadanie: Estymacja lambda w rozkladzie wykladniczym Exp(lambda), E(X) = 1/lambda.")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "--- Metoda I: Oparcie o pierwszy moment ---")
    kroki <- c(kroki, "Krok 1: Moment teoretyczny E(X) = 1/lambda")
    kroki <- c(kroki, "Krok 2: Moment z proby m1 = X_bar")
    kroki <- c(kroki, "Krok 3: Przyrownujemy: 1/lambda = X_bar")
    kroki <- c(kroki, "Krok 4: lambda_hat = 1 / X_bar")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "--- Metoda II: Oparcie o drugi moment ---")
    kroki <- c(kroki, "Krok 1: E(X^2) = Var(X) + [E(X)]^2 = 1/lambda^2 + 1/lambda^2 = 2/lambda^2")
    kroki <- c(kroki, "Krok 2: Moment z proby m2 = (1/n) * sum(X_i^2)")
    kroki <- c(kroki, "Krok 3: Przyrownujemy: 2/lambda^2 = m2")
    kroki <- c(kroki, "Krok 4: lambda_hat = sqrt(2/m2) = sqrt(2n / sum(X_i^2))")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Wniosek: Obie metody daja rozne estymatory. Estymator z I momentu jest efektywniejszy.")
    
  } else {
    kroki <- c(kroki, paste("Rozwiazanie dla rozkladu '", rozklad, "' i parametrow:", paste(parametry, collapse=", "), "nie jest jeszcze zaimplementowane."))
  }
  
  cat(paste(kroki, collapse = "\n"))
  cat("\n")
  invisible(kroki)
}

#' Rozwiaz zadanie z Metody Najwiekszej Wiarygodnosci (MNW)
#'
#' Wyznacza estymatory parametrow rozkladu metoda NW,
#' pokazujac pelne wyprowadzenie matematyczne krok po kroku.
#'
#' @param rozklad Nazwa rozkladu: "wykladniczy", "poisson", "normalny_sigma",
#'   "jednostajny", "pareto", "gamma_lambda", "geometryczny", "weibull_beta"
#' @param parametr Nazwa szukanego parametru
#' @return Niewidocznie zwraca wektor krokow (invisible), drukuje na konsoli
#' @export
rozwiaz_mnw <- function(rozklad, parametr) {
  kroki <- c()
  kroki <- c(kroki, paste("=== METODA NAJWIEKSZEJ WIARYGODNOSCI (MNW) | Rozklad:", rozklad, "==="))
  
  if (rozklad == "wykladniczy" && parametr == "lambda") {
    kroki <- c(kroki, "Zadanie: Estymator NW dla lambda w rozkladzie Ex(lambda), f(x)=lambda*exp(-lambda*x).")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 1: Funkcja gestosci: f(x; lambda) = lambda * exp(-lambda * x), x > 0")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 2: Funkcja wiarygodnosci:")
    kroki <- c(kroki, "  L(lambda) = prod_{i=1}^n f(x_i; lambda)")
    kroki <- c(kroki, "           = prod_{i=1}^n [lambda * exp(-lambda * x_i)]")
    kroki <- c(kroki, "           = lambda^n * exp(-lambda * sum(x_i))")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 3: Logarytm funkcji wiarygodnosci (log-likelihood):")
    kroki <- c(kroki, "  l(lambda) = ln L(lambda) = n*ln(lambda) - lambda*sum(x_i)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 4: Pochodna wzgledem lambda:")
    kroki <- c(kroki, "  dl/dlambda = n/lambda - sum(x_i)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 5: Przyrownanie do zera i wyznaczenie estymatora:")
    kroki <- c(kroki, "  n/lambda - sum(x_i) = 0")
    kroki <- c(kroki, "  n/lambda = sum(x_i)")
    kroki <- c(kroki, "  lambda_hat = n / sum(x_i) = 1 / X_bar")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 6: Weryfikacja (d^2l/dlambda^2 < 0):")
    kroki <- c(kroki, "  d^2l/dlambda^2 = -n/lambda^2 < 0  => jest to maksimum. Estymator poprawny.")
    
  } else if ((rozklad == "poisson" && parametr == "theta") || (rozklad == "poisson" && parametr == "lambda")) {
    par_name <- parametr
    kroki <- c(kroki, paste("Zadanie: Estymator NW dla", par_name, "w rozkladzie Poi(", par_name, ")."))
    kroki <- c(kroki, "")
    kroki <- c(kroki, paste("Krok 1: Funkcja prawdopodobienstwa: P(X=x;", par_name, ") = exp(-", par_name, ") *", par_name, "^x / x!"))
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 2: Funkcja wiarygodnosci:")
    kroki <- c(kroki, paste("  L(", par_name, ") = prod_{i=1}^n P(X=x_i)"))
    kroki <- c(kroki, paste("           = exp(-n*", par_name, ") *", par_name, "^(sum(x_i)) / prod(x_i!)"))
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 3: Log-likelihood:")
    kroki <- c(kroki, paste("  l(", par_name, ") = -n*", par_name, " + sum(x_i)*ln(", par_name, ") - ln(prod(x_i!))"))
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 4: Pochodna:")
    kroki <- c(kroki, paste("  dl/d", par_name, " = -n + sum(x_i)/", par_name))
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 5: Przyrownanie do zera:")
    kroki <- c(kroki, paste("  -n + sum(x_i)/", par_name, " = 0"))
    kroki <- c(kroki, paste("  ", par_name, "_hat = sum(x_i) / n = X_bar"))
    
  } else if (rozklad == "normalny_sigma" && parametr == "sigma") {
    kroki <- c(kroki, "Zadanie: Estymator NW dla sigma w rozkladzie N(mu, sigma^2), mu znane.")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 1: Funkcja gestosci: f(x; sigma) = (1/(sigma*sqrt(2*pi))) * exp(-(x-mu)^2 / (2*sigma^2))")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 2: Log-likelihood:")
    kroki <- c(kroki, "  l(sigma) = -n*ln(sigma) - n/2*ln(2*pi) - sum((x_i - mu)^2) / (2*sigma^2)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 3: Pochodna wzgledem sigma:")
    kroki <- c(kroki, "  dl/dsigma = -n/sigma + sum((x_i - mu)^2) / sigma^3")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 4: Przyrownanie do zera:")
    kroki <- c(kroki, "  -n/sigma + sum((x_i - mu)^2) / sigma^3 = 0")
    kroki <- c(kroki, "  sigma^2 = sum((x_i - mu)^2) / n")
    kroki <- c(kroki, "  sigma_hat = sqrt(sum((x_i - mu)^2) / n)")
    
  } else if (rozklad == "jednostajny" && parametr == "theta") {
    kroki <- c(kroki, "Zadanie: Estymator NW dla theta w rozkladzie U(-theta, theta).")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 1: Funkcja gestosci: f(x; theta) = 1/(2*theta) dla x w (-theta, theta), 0 poza")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 2: Funkcja wiarygodnosci:")
    kroki <- c(kroki, "  L(theta) = prod_{i=1}^n f(x_i; theta) = (1/(2*theta))^n = 1/(2^n * theta^n)")
    kroki <- c(kroki, "  pod warunkiem: max|x_i| <= theta")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 3: Analiza L(theta):")
    kroki <- c(kroki, "  L(theta) = (2*theta)^(-n) jest malejaca wzgledem theta.")
    kroki <- c(kroki, "  Zatem L(theta) jest maksymalna dla najmniejszego dopuszczalnego theta.")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 4: Najmniejsze dopuszczalne theta:")
    kroki <- c(kroki, "  Warunek: theta >= max(|x_1|, ..., |x_n|)")
    kroki <- c(kroki, "  theta_hat = max(|X_1|, ..., |X_n|) = max|X_i|")
    
  } else if (rozklad == "pareto" && parametr == "alpha") {
    kroki <- c(kroki, "Zadanie: Estymator NW dla alpha w rozkladzie Pareto Pa(1, alpha).")
    kroki <- c(kroki, "  Gestosc: f(t; alpha) = alpha / t^(alpha+1) * I_{[1, inf)}(t)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 1: Funkcja wiarygodnosci:")
    kroki <- c(kroki, "  L(alpha) = prod_{i=1}^n [alpha / x_i^(alpha+1)]")
    kroki <- c(kroki, "           = alpha^n / prod(x_i^(alpha+1))")
    kroki <- c(kroki, "           = alpha^n * exp(-(alpha+1) * sum(ln(x_i)))")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 2: Log-likelihood:")
    kroki <- c(kroki, "  l(alpha) = n*ln(alpha) - (alpha+1)*sum(ln(x_i))")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 3: Pochodna:")
    kroki <- c(kroki, "  dl/dalpha = n/alpha - sum(ln(x_i))")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 4: Wyznaczenie estymatora:")
    kroki <- c(kroki, "  n/alpha = sum(ln(x_i))")
    kroki <- c(kroki, "  alpha_hat = n / sum(ln(x_i))")
    
  } else if (rozklad == "geometryczny" && parametr == "theta") {
    kroki <- c(kroki, "Zadanie: Estymator NW dla theta w rozkladzie geometrycznym.")
    kroki <- c(kroki, "  P(T=k) = (1-theta) * theta^(k-1), k = 1, 2, ..., theta in (0,1)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 1: Funkcja wiarygodnosci:")
    kroki <- c(kroki, "  L(theta) = prod_{i=1}^n [(1-theta) * theta^(t_i - 1)]")
    kroki <- c(kroki, "           = (1-theta)^n * theta^(sum(t_i) - n)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 2: Log-likelihood:")
    kroki <- c(kroki, "  l(theta) = n*ln(1-theta) + (sum(t_i) - n)*ln(theta)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 3: Pochodna:")
    kroki <- c(kroki, "  dl/dtheta = -n/(1-theta) + (sum(t_i) - n)/theta")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 4: Wyznaczenie estymatora:")
    kroki <- c(kroki, "  -n/(1-theta) + (sum(t_i) - n)/theta = 0")
    kroki <- c(kroki, "  Mnozac przez theta*(1-theta):")
    kroki <- c(kroki, "  -n*theta + (sum(t_i) - n)*(1-theta) = 0")
    kroki <- c(kroki, "  -n*theta + sum(t_i) - n - sum(t_i)*theta + n*theta = 0")
    kroki <- c(kroki, "  sum(t_i) - n - sum(t_i)*theta = 0")
    kroki <- c(kroki, "  theta_hat = (sum(t_i) - n) / sum(t_i) = 1 - n/sum(t_i) = 1 - 1/T_bar")
    
  } else if (rozklad == "weibull_beta" && parametr == "beta") {
    kroki <- c(kroki, "Zadanie: Estymator NW dla beta w rozkladzie Weibulla.")
    kroki <- c(kroki, "  Gestosc: f(t; beta) = alpha*beta*t^(alpha-1)*exp(-beta*t^alpha), alpha znane, beta > 0")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 1: Funkcja wiarygodnosci:")
    kroki <- c(kroki, "  L(beta) = prod_{i=1}^n [alpha*beta*x_i^(alpha-1)*exp(-beta*x_i^alpha)]")
    kroki <- c(kroki, "           = (alpha*beta)^n * prod(x_i^(alpha-1)) * exp(-beta*sum(x_i^alpha))")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 2: Log-likelihood:")
    kroki <- c(kroki, "  l(beta) = n*ln(alpha) + n*ln(beta) + (alpha-1)*sum(ln(x_i)) - beta*sum(x_i^alpha)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 3: Pochodna wzgledem beta:")
    kroki <- c(kroki, "  dl/dbeta = n/beta - sum(x_i^alpha)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 4: Wyznaczenie estymatora:")
    kroki <- c(kroki, "  n/beta = sum(x_i^alpha)")
    kroki <- c(kroki, "  beta_hat = n / sum(x_i^alpha)")
    
  } else if (rozklad == "gamma_lambda" && parametr == "lambda") {
    kroki <- c(kroki, "Zadanie: Estymator NW dla lambda w rozkladzie Gamma(lambda, alpha), alpha znane.")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 1: Gestosc: f(x; lambda) = lambda^alpha / Gamma(alpha) * x^(alpha-1) * exp(-lambda*x)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 2: Log-likelihood:")
    kroki <- c(kroki, "  l(lambda) = n*alpha*ln(lambda) - n*ln(Gamma(alpha)) + (alpha-1)*sum(ln(x_i)) - lambda*sum(x_i)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 3: Pochodna:")
    kroki <- c(kroki, "  dl/dlambda = n*alpha/lambda - sum(x_i)")
    kroki <- c(kroki, "")
    kroki <- c(kroki, "Krok 4: Wyznaczenie estymatora:")
    kroki <- c(kroki, "  n*alpha/lambda = sum(x_i)")
    kroki <- c(kroki, "  lambda_hat = n*alpha / sum(x_i) = alpha / X_bar")
    
  } else {
    kroki <- c(kroki, paste("Rozwiazanie dla rozkladu '", rozklad, "' i parametru '", parametr, "' nie jest jeszcze zaimplementowane."))
  }
  
  cat(paste(kroki, collapse = "\n"))
  cat("\n")
  invisible(kroki)
}
