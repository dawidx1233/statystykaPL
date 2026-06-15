#' Rozpoznaj typ zadania statystycznego na podstawie tresci
#'
#' Analizuje tresc zadania i rozpoznaje jego typ statystyczny.
#' Obsluguje polskie znaki diakrytyczne w tresci zadania.
#'
#' @param tresc Tresc zadania jako ciag znakow
#' @return Ciag znakow z nazwa rozpoznanego typu zadania
#' @export
rozpoznaj_zadanie <- function(tresc) {
  tresc_lower <- tolower(tresc)
  
  # Usuwamy polskie znaki dla uproszczenia dopasowania
  tresc_ascii <- chartr(
    "\u0105\u0107\u0119\u0142\u0144\u00f3\u015b\u017a\u017c\u0104\u0106\u0118\u0141\u0143\u00d3\u015a\u0179\u017b",
    "acelnoszz ACELNOSZZ",
    tresc_lower
  )
  
  if (grepl("metod.*moment", tresc_ascii)) {
    return("Metoda Momentow (MM)")
  } else if (grepl("najwi.*wiarygod", tresc_ascii) || grepl("estymator nw", tresc_ascii) || grepl("\\bmnw\\b", tresc_ascii)) {
    return("Metoda Najwiekszej Wiarygodnosci (MNW)")
  } else if (grepl("przedzia.*ufno", tresc_ascii)) {
    return("Przedzial Ufnosci")
  } else if (grepl("regresj", tresc_ascii) || grepl("najmniejsz.*kwadrat", tresc_ascii) || grepl("\\bmnk\\b", tresc_ascii)) {
    return("Regresja Liniowa (MNK)")
  } else {
    return("Nie rozpoznano typu zadania. Sprawdz, czy zadanie zawiera slowa kluczowe: 'metoda momentow', 'wiarygodnosc', 'przedzial ufnosci', 'regresja'.")
  }
}
