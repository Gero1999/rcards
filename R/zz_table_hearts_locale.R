# Text for the Hearts table and its contextual Help.
locale_catalog <- c(locale_catalog, list(
  "PASS" = c(
    es = "PASE",
    de = "WEITERGABE",
    it = "PASSAGGIO",
    pt = "PASSE",
    zh = "\u4f20\u724c",
    `zh-Hant` = "\u50b3\u724c"
  ),
  "PLAY" = c(
    es = "JUEGO",
    de = "SPIEL",
    it = "GIOCO",
    pt = "JOGO",
    zh = "\u51fa\u724c",
    `zh-Hant` = "\u51fa\u724c"
  ),
  "Score: %s" = c(
    es = "Puntuaci\u00f3n: %s",
    de = "Punktestand: %s",
    it = "Punteggio: %s",
    pt = "Pontua\u00e7\u00e3o: %s",
    zh = "\u5206\u6570\uff1a%s",
    `zh-Hant` = "\u5206\u6578\uff1a%s"
  ),
  "Pass cards" = c(
    es = "Pasar cartas",
    de = "Karten weitergeben",
    it = "Passa le carte",
    pt = "Passar cartas",
    zh = "\u4f20\u724c",
    `zh-Hant` = "\u50b3\u724c"
  ),
  "Play card" = c(
    es = "Jugar carta",
    de = "Karte spielen",
    it = "Gioca la carta",
    pt = "Jogar carta",
    zh = "\u51fa\u724c",
    `zh-Hant` = "\u51fa\u724c"
  ),
  "Select three cards to pass." = c(
    es = "Selecciona tres cartas para pasar.",
    de = "W\u00e4hle drei Karten zum Weitergeben.",
    it = "Seleziona tre carte da passare.",
    pt = "Selecione tr\u00eas cartas para passar.",
    zh = "\u9009\u62e9\u4e09\u5f20\u8981\u4f20\u51fa\u7684\u724c\u3002",
    `zh-Hant` = "\u9078\u64c7\u4e09\u5f35\u8981\u50b3\u51fa\u7684\u724c\u3002"
  ),
  "Select a legal card to play." = c(
    es = "Selecciona una carta permitida para jugar.",
    de = "W\u00e4hle eine erlaubte Karte zum Spielen.",
    it = "Seleziona una carta consentita da giocare.",
    pt = "Selecione uma carta permitida para jogar.",
    zh = "\u9009\u62e9\u4e00\u5f20\u53ef\u4ee5\u6253\u51fa\u7684\u724c\u3002",
    `zh-Hant` = "\u9078\u64c7\u4e00\u5f35\u53ef\u4ee5\u6253\u51fa\u7684\u724c\u3002"
  ),
  "Select the required number of legal cards" = c(
    es = "Selecciona el n\u00famero requerido de cartas permitidas",
    de = "W\u00e4hle die erforderliche Anzahl an erlaubten Karten",
    it = "Seleziona il numero richiesto di carte consentite",
    pt = "Selecione a quantidade exigida de cartas permitidas",
    zh = "\u8bf7\u9009\u62e9\u89c4\u5b9a\u6570\u91cf\u7684\u53ef\u7528\u724c",
    `zh-Hant` = "\u8acb\u9078\u64c7\u898f\u5b9a\u6578\u91cf\u7684\u53ef\u7528\u724c"
  ),
  "Hearts have been broken" = c(
    es = "Ya se han roto los corazones",
    de = "Herz wurde ge\u00f6ffnet",
    it = "I cuori sono stati aperti",
    pt = "Copas j\u00e1 foram abertas",
    zh = "\u7ea2\u6843\u5df2\u7834",
    `zh-Hant` = "\u7d05\u5fc3\u5df2\u7834"
  ),
  "Hearts have not been broken" = c(
    es = "A\u00fan no se han roto los corazones",
    de = "Herz ist noch nicht ge\u00f6ffnet",
    it = "I cuori non sono ancora stati aperti",
    pt = "Copas ainda n\u00e3o foram abertas",
    zh = "\u7ea2\u6843\u672a\u7834",
    `zh-Hant` = "\u7d05\u5fc3\u672a\u7834"
  )
))

table_help_catalog[["en"]]$games$hearts <- c(
  "Play with three bots. Each deal starts by passing three cards left, right, or across the table in rotation. Keep your original hand every fourth deal.",
  "The 2 of clubs starts play. Follow the suit led when you can. Avoid point cards on the first trick when possible. Lead hearts only after a heart has been played, unless your hand contains only hearts.",
  "Each heart is worth one point and the queen of spades is worth thirteen. Taking all 26 puts those points on each opponent instead. When anyone reaches the score limit, the lowest total wins."
)
table_help_catalog[["es"]]$games$hearts <- c(
  "Juega con tres bots. Cada reparto empieza pasando tres cartas a la izquierda, a la derecha o al frente por turnos. Conserva tu mano original cada cuarto reparto.",
  "Empieza el dos de tr\u00e9boles. Sigue el palo inicial si puedes. Evita las cartas que punt\u00faan en la primera baza si es posible. Solo puedes salir con corazones despu\u00e9s de que se juegue uno, salvo si en tu mano solo quedan corazones.",
  "Cada coraz\u00f3n vale un punto y la reina de picas vale trece. Si tomas los 26 puntos, se suman a cada oponente. Cuando alguien llega al l\u00edmite, gana quien tenga el total m\u00e1s bajo."
)
table_help_catalog[["de"]]$games$hearts <- c(
  "Du spielst mit drei Bots. Gib zu Beginn drei Karten abwechselnd nach links, rechts oder gegen\u00fcber weiter. In jeder vierten Runde beh\u00e4ltst du deine urspr\u00fcnglichen Karten.",
  "Die Kreuz-Zwei er\u00f6ffnet. Bediene die angespielte Farbe, wenn du kannst. Vermeide Punktekarten im ersten Stich, wenn m\u00f6glich. Spiele Herz erst aus, nachdem ein Herz gefallen ist, au\u00dfer du hast nur noch Herz.",
  "Jedes Herz bringt einen Punkt und die Pik-Dame dreizehn. Erzielst du alle 26 Punkte, erh\u00e4lt jeder Gegner sie stattdessen. Sobald jemand das Punktelimit erreicht, gewinnt der niedrigste Punktestand."
)
table_help_catalog[["it"]]$games$hearts <- c(
  "Giochi con tre bot. Ogni mano inizia passando tre carte a sinistra, a destra o di fronte a rotazione. Ogni quarta mano conservi le carte originali.",
  "Apre il due di fiori. Rispondi al seme di apertura se puoi. Evita carte che valgono punti nella prima presa, se possibile. Puoi aprire con cuori dopo che \u00e8 stato giocato un cuore, oppure se hai solo cuori.",
  "Ogni cuore vale un punto e la donna di picche ne vale tredici. Se prendi tutti i 26 punti, vanno a ogni avversario. Quando qualcuno raggiunge il limite, vince chi ha il totale pi\u00f9 basso."
)
table_help_catalog[["pt"]]$games$hearts <- c(
  "Jogue com tr\u00eas bots. No in\u00edcio de cada rodada, passe tr\u00eas cartas para a esquerda, direita ou frente em rota\u00e7\u00e3o. A cada quarta rodada, mantenha as cartas originais.",
  "O dois de paus inicia a partida. Siga o naipe inicial se puder. Evite cartas que pontuam na primeira vaza quando poss\u00edvel. S\u00f3 abra com copas depois que uma carta de copas for jogada, a menos que voc\u00ea s\u00f3 tenha copas.",
  "Cada carta de copas vale um ponto e a dama de espadas vale treze. Se voc\u00ea fizer os 26 pontos, cada advers\u00e1rio os recebe. Quando algu\u00e9m atinge o limite, vence quem tiver o menor total."
)
table_help_catalog[["zh"]]$games$hearts <- c(
  "\u4e0e\u4e09\u540d\u673a\u5668\u4eba\u4e00\u8d77\u6e38\u73a9\u3002\u6bcf\u5c40\u5f00\u5c40\u8f6e\u6d41\u5411\u5de6\u3001\u5411\u53f3\u6216\u5411\u5bf9\u9762\u4f20\u4e09\u5f20\u724c\u3002\u6bcf\u7b2c\u56db\u5c40\u4fdd\u7559\u539f\u6765\u7684\u624b\u724c\u3002",
  "\u6885\u82b1 2 \u9996\u5148\u51fa\u724c\u3002\u6709\u540c\u82b1\u8272\u5c31\u5fc5\u987b\u8ddf\u724c\u3002\u7b2c\u4e00\u58a9\u5e94\u5c3d\u91cf\u907f\u514d\u6253\u51fa\u8ba1\u5206\u724c\u3002\u9664\u975e\u624b\u4e2d\u53ea\u6709\u7ea2\u6843\uff0c\u5426\u5219\u8981\u7b49\u5df2\u6709\u7ea2\u6843\u6253\u51fa\u540e\u624d\u80fd\u9886\u51fa\u7ea2\u6843\u3002",
  "\u6bcf\u5f20\u7ea2\u6843\u8ba1\u4e00\u5206\uff0c\u9ed1\u6843 Q \u8ba1\u5341\u4e09\u5206\u3002\u62ff\u5230\u5168\u90e8 26 \u5206\u65f6\uff0c\u6539\u7531\u6bcf\u540d\u5bf9\u624b\u5404\u52a0 26 \u5206\u3002\u6709\u4eba\u8fbe\u5230\u5206\u6570\u4e0a\u9650\u65f6\uff0c\u603b\u5206\u6700\u4f4e\u8005\u83b7\u80dc\u3002"
)
table_help_catalog[["zh-Hant"]]$games$hearts <- c(
  "\u8207\u4e09\u540d\u6a5f\u5668\u4eba\u5c0d\u6230\u3002\u6bcf\u5c40\u958b\u5c40\u8f2a\u6d41\u5411\u5de6\u3001\u5411\u53f3\u6216\u5411\u5c0d\u9762\u50b3\u4e09\u5f35\u724c\u3002\u6bcf\u7b2c\u56db\u5c40\u4fdd\u7559\u539f\u4f86\u7684\u624b\u724c\u3002",
  "\u6885\u82b1 2 \u9996\u5148\u51fa\u724c\u3002\u6709\u540c\u82b1\u8272\u5c31\u5fc5\u9808\u8ddf\u724c\u3002\u7b2c\u4e00\u58a9\u61c9\u76e1\u91cf\u907f\u514d\u6253\u51fa\u8a08\u5206\u724c\u3002\u9664\u975e\u624b\u4e2d\u53ea\u6709\u7d05\u5fc3\uff0c\u5426\u5247\u8981\u7b49\u5df2\u6709\u7d05\u5fc3\u6253\u51fa\u5f8c\u624d\u80fd\u9818\u51fa\u7d05\u5fc3\u3002",
  "\u6bcf\u5f35\u7d05\u5fc3\u8a08\u4e00\u5206\uff0c\u9ed1\u6843 Q \u8a08\u5341\u4e09\u5206\u3002\u62ff\u5230\u5168\u90e8 26 \u5206\u6642\uff0c\u6539\u7531\u6bcf\u540d\u5c0d\u624b\u5404\u52a0 26 \u5206\u3002\u6709\u4eba\u9054\u5230\u5206\u6578\u4e0a\u9650\u6642\uff0c\u7e3d\u5206\u6700\u4f4e\u8005\u7372\u52dd\u3002"
)
