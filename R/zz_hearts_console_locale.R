# Display text for the Hearts console.
locale_catalog <- c(locale_catalog, list(
  "Hearts" = c(
    es = "Corazones",
    de = "Hearts",
    it = "Cuori",
    pt = "Copas",
    zh = "\u7ea2\u5fc3\u5927\u6218",
    `zh-Hant` = "\u7d05\u5fc3\u5927\u6230"
  ),
  "Pass left" = c(
    es = "Pasar a la izquierda",
    de = "Nach links weitergeben",
    it = "Passa a sinistra",
    pt = "Passe \u00e0 esquerda",
    zh = "\u5411\u5de6\u4f20\u724c",
    `zh-Hant` = "\u5411\u5de6\u50b3\u724c"
  ),
  "Pass right" = c(
    es = "Pasar a la derecha",
    de = "Nach rechts weitergeben",
    it = "Passa a destra",
    pt = "Passe \u00e0 direita",
    zh = "\u5411\u53f3\u4f20\u724c",
    `zh-Hant` = "\u5411\u53f3\u50b3\u724c"
  ),
  "Pass across" = c(
    es = "Pasar al jugador de enfrente",
    de = "Gegen\u00fcber weitergeben",
    it = "Passa a chi siede di fronte",
    pt = "Passe ao jogador da frente",
    zh = "\u5411\u5bf9\u5bb6\u4f20\u724c",
    `zh-Hant` = "\u5411\u5c0d\u5bb6\u50b3\u724c"
  ),
  "Hold (no pass)" = c(
    es = "Conservar las cartas",
    de = "Karten behalten",
    it = "Tieni le carte",
    pt = "Mantenha as cartas",
    zh = "\u4fdd\u7559\u624b\u724c",
    `zh-Hant` = "\u4fdd\u7559\u624b\u724c"
  ),
  "Current trick" = c(
    es = "Baza actual",
    de = "Aktueller Stich",
    it = "Presa in corso",
    pt = "Vaza atual",
    zh = "\u672c\u58a9",
    `zh-Hant` = "\u672c\u58a9"
  ),
  "Round points: %s" = c(
    es = "Puntos de la ronda: %s",
    de = "Punkte der Runde: %s",
    it = "Punti del turno: %s",
    pt = "Pontos da rodada: %s",
    zh = "\u672c\u5c40\u5f97\u5206\uff1a%s",
    `zh-Hant` = "\u672c\u5c40\u5f97\u5206\uff1a%s"
  ),
  "Trick won by %s (%s points)" = c(
    es = "%s gana la baza (%s puntos)",
    de = "%s gewinnt den Stich (%s Punkte)",
    it = "%s vince la presa (%s punti)",
    pt = "%s vence a vaza (%s pontos)",
    zh = "%s \u8d62\u5f97\u672c\u58a9\uff08%s \u5206\uff09",
    `zh-Hant` = "%s \u8d0f\u5f97\u672c\u58a9\uff08%s \u5206\uff09"
  ),
  "Shoot the moon: %s" = c(
    es = "Luna conseguida por %s",
    de = "Durchmarsch: %s",
    it = "Cappotto: %s",
    pt = "%s acertou a lua",
    zh = "\u5168\u6536\u7f5a\u5206\uff1a%s",
    `zh-Hant` = "\u5168\u6536\u7f70\u5206\uff1a%s"
  ),
  "Pass three cards by position (e.g. %s 1 4 7)." = c(
    es = "Pasa tres cartas por posici\u00f3n (p. ej., %s 1 4 7).",
    de = "Drei Kartenpositionen zum Weitergeben eingeben (z. B. %s 1 4 7).",
    it = "Passa tre carte indicando le posizioni (es. %s 1 4 7).",
    pt = "Passe tr\u00eas cartas usando as posi\u00e7\u00f5es (ex.: %s 1 4 7).",
    zh = "\u8f93\u5165\u4e09\u4e2a\u4f4d\u7f6e\u4f20\u724c\uff08\u4f8b\u5982 %s 1 4 7\uff09\u3002",
    `zh-Hant` = "\u8f38\u5165\u4e09\u500b\u4f4d\u7f6e\u50b3\u724c\uff08\u4f8b\u5982 %s 1 4 7\uff09\u3002"
  ),
  "Play one of these positions: %s" = c(
    es = "Juega una carta de estas posiciones: %s",
    de = "Karte aus einer dieser Positionen spielen: %s",
    it = "Gioca una carta da una di queste posizioni: %s",
    pt = "Jogue uma carta de uma destas posi\u00e7\u00f5es: %s",
    zh = "\u4ece\u8fd9\u4e9b\u4f4d\u7f6e\u9009\u4e00\u5f20\u724c\u6253\u51fa\uff1a%s",
    `zh-Hant` = "\u5f9e\u9019\u4e9b\u4f4d\u7f6e\u9078\u4e00\u5f35\u724c\u6253\u51fa\uff1a%s"
  ),
  "Three card positions (or q to quit): " = c(
    es = "Tres posiciones de cartas (o q para salir): ",
    de = "Drei Kartenpositionen (oder q zum Beenden): ",
    it = "Tre posizioni delle carte (o q per uscire): ",
    pt = "Tr\u00eas posi\u00e7\u00f5es de cartas (ou q para sair): ",
    zh = "\u4e09\u4e2a\u624b\u724c\u4f4d\u7f6e\uff08\u6216\u8f93\u5165 q \u9000\u51fa\uff09\uff1a",
    `zh-Hant` = "\u4e09\u500b\u624b\u724c\u4f4d\u7f6e\uff08\u6216\u8f38\u5165 q \u96e2\u958b\uff09\uff1a"
  ),
  "Choose three distinct listed hand positions" = c(
    es = "Elige tres posiciones distintas de la lista",
    de = "Drei unterschiedliche angezeigte Kartenpositionen w\u00e4hlen",
    it = "Scegli tre posizioni diverse tra quelle mostrate",
    pt = "Escolha tr\u00eas posi\u00e7\u00f5es diferentes da lista",
    zh = "\u8bf7\u9009\u62e9\u4e09\u4e2a\u4e0d\u540c\u7684\u53ef\u7528\u624b\u724c\u4f4d\u7f6e",
    `zh-Hant` = "\u8acb\u9078\u64c7\u4e09\u500b\u4e0d\u540c\u7684\u53ef\u7528\u624b\u724c\u4f4d\u7f6e"
  )
))
