library(shiny)
library(leaflet)
library(bslib)
library(dplyr)
library(jsonlite)
library(httr)
library(ggplot2)
library(base64enc)
library(officer)

# ==============================================================================
# 1. BANCO LOCAL (CSV) + GUIA DE INSETOS E ABELHAS + INTERNET (CLIMA E FOTOS)
# ==============================================================================

ARQUIVO_HIST <- "historico_etnobiotech_v67.csv"

rotulo_tipo <- function(tipo) {
  case_when(
    tipo == "rocado"  ~ "Horta / SAF",
    tipo == "colmeia" ~ "Meliponicultura (Mel)",
    tipo == "agua"    ~ "Aquaponia / Água",
    tipo == "aves"    ~ "Aves / Quintal Produtivo",
    TRUE              ~ tipo
  )
}

banco_pragas <- data.frame(
  id = c("lagarta", "pulgao", "fungo", "abelha"),
  nome = c(
    "Lagarta-do-cartucho (Milho)",
    "Pulgão (Bichinho que suga a folha)",
    "Ferrugem / Fungo nas folhas",
    "Abelha Jandaíra (Sem ferrão)"
  ),
  nome_cientifico = c(
    "Spodoptera frugiperda",
    "Aphidoidea",
    "Puccinia sorghi",
    "Melipona subnitida"
  ),
  biologia = c(
    "A lagarta é o filhote de uma mariposa. Ela se esconde dentro do miolo das folhas novas do milho e come a planta de noite, deixando as folhas furadas.",
    "São bichinhos bem pequenos que ficam juntos nas folhas e brotos novos, chupando a força da planta. Eles aumentam muito rápido no calor e tempo seco.",
    "São manchas amarelas, alaranjadas ou escuras que se espalham pelo vento e pela água. Gostam de lugar muito úmido, fechado e sem vento.",
    "A abelha sem ferrão não é praga! Ela ajuda o roçado a dar mais frutos, sementes e mel. É uma riqueza do Sertão e da agricultura familiar."
  ),
  manejo = c(
    "Use calda natural de nim ou de pimenta-com-alho bem cedinho. Deixar mato nativo perto da roça ajuda, pois atrai passarinhos e vespas que comem a lagarta.",
    "Borrife água com um pouco de sabão neutro ou óleo de nim. Plantar coentro ou cravo perto da horta atrai joaninhas, que comem os pulgões.",
    "Evite molhar as folhas de noite. Pode os galhos muito fechados para o vento passar e use calda bordalesa ou leite cru misturado com água nas folhas.",
    "Não use veneno perto das caixas! Deixe flores o ano inteiro, sombra boa e água limpa sempre perto das abelhas."
  ),
  polinizadores = c(
    "Se precisar passar qualquer calda natural, faça depois das 5 da tarde, quando as abelhas já voltaram para casa.",
    "Evite veneno forte, pois ele mata também as abelhas e as joaninhas que ajudam a cuidar da roça.",
    "Veneno contra fungo faz mal para a saúde das abelhas. O melhor é prevenir com vento circulando e caldas naturais.",
    "Uma única caixa de abelha visita milhares de flores por dia e ajuda o roçado a produzir muito mais."
  ),
  curiosidade = c(
    "Uma mariposa só pode botar até 1.500 ovos. Por isso, dar uma olhada na roça toda semana evita perder a colheita.",
    "No tempo quente, os pulgões nascem já prontos para ter mais filhotes — por isso aparecem tão rápido de um dia para o outro.",
    "Cobrir a terra com palha ajuda a não deixar a doença da terra respingar para as folhas quando chove.",
    "A Jandaíra aguenta bem o sol quente da Caatinga e faz um mel muito bom para a saúde e para gerar renda para a família."
  ),
  stringsAsFactors = FALSE
)

buscar_foto_especie <- function(nome_cientifico) {
  tryCatch({
    url <- sprintf(
      "https://api.inaturalist.org/v1/taxa?q=%s&per_page=1",
      URLencode(nome_cientifico, reserved = TRUE)
    )
    res <- GET(url, timeout(5))
    if (status_code(res) == 200) {
      d <- fromJSON(content(res, "text", encoding = "UTF-8"))
      if (length(d$results) > 0 && !is.null(d$results$default_photo$medium_url[1])) {
        return(list(
          url = d$results$default_photo$medium_url[1],
          credito = ifelse(
            !is.null(d$results$default_photo$attribution[1]),
            d$results$default_photo$attribution[1],
            "iNaturalist"
          ),
          ok = TRUE
        ))
      }
    }
    return(list(ok = FALSE))
  }, error = function(e) {
    return(list(ok = FALSE))
  })
}

buscar_clima_completo <- function(lat = -8.050306, lon = -34.949134) {
  padrao <- list(
    chuva_mm      = 2.5,
    vento_max_kmh = 18.0,
    radiacao_mj   = 19.5,
    uv_max        = 9.0,
    temp_max      = 31.0,
    temp_min      = 22.0,
    et0_mm        = 4.8,
    online        = FALSE
  )
  tryCatch({
    url <- sprintf(
      paste0(
        "https://api.open-meteo.com/v1/forecast?",
        "latitude=%.4f&longitude=%.4f",
        "&daily=precipitation_sum,wind_speed_10m_max,shortwave_radiation_sum,",
        "uv_index_max,temperature_2m_max,temperature_2m_min,et0_fao_evapotranspiration",
        "&forecast_days=5&timezone=America/Recife"
      ),
      lat, lon
    )
    res <- GET(url, timeout(5))
    if (status_code(res) == 200) {
      d <- fromJSON(content(res, "text", encoding = "UTF-8"))$daily
      return(list(
        chuva_mm      = round(sum(d$precipitation_sum, na.rm = TRUE), 1),
        vento_max_kmh = round(max(d$wind_speed_10m_max, na.rm = TRUE), 1),
        radiacao_mj   = round(mean(d$shortwave_radiation_sum, na.rm = TRUE), 1),
        uv_max        = round(max(d$uv_index_max, na.rm = TRUE), 1),
        temp_max      = round(mean(d$temperature_2m_max, na.rm = TRUE), 1),
        temp_min      = round(mean(d$temperature_2m_min, na.rm = TRUE), 1),
        et0_mm        = round(mean(d$et0_fao_evapotranspiration, na.rm = TRUE), 1),
        online        = TRUE
      ))
    }
    return(padrao)
  }, error = function(e) {
    return(padrao)
  })
}

gerar_texto_clima_lavoura <- function(clima) {
  dica_vento <- if (clima$vento_max_kmh > 25) {
    "Vento muito forte: não passe calda nas folhas hoje para o vento não levar o produto embora. Proteja as mudas novas."
  } else if (clima$vento_max_kmh > 15) {
    "Vento médio: se for passar calda natural, faça bem cedo (antes das 8h) ou no fim da tarde."
  } else {
    "Vento fraco: bom tempo para cuidar da roça e passar caldas naturais."
  }

  dica_luz <- if (clima$radiacao_mj >= 20) {
    "Sol bem forte: ajuda as plantas e seca melhor o mel, mas coloque palha na terra para ela não secar rápido demais."
  } else if (clima$radiacao_mj >= 14) {
    "Sol moderado: tempo bom para a planta crescer sem sofrer muito calor."
  } else {
    "Tempo mais nublado: fique de olho nas folhas molhadas para não dar fungo."
  }

  nivel_uv <- if (clima$uv_max >= 11) {
    "MUITO PERIGOSO"
  } else if (clima$uv_max >= 8) {
    "MUITO FORTE"
  } else if (clima$uv_max >= 6) {
    "FORTE"
  } else if (clima$uv_max >= 3) {
    "MÉDIO"
  } else {
    "FRACO"
  }

  dica_saude <- if (clima$uv_max >= 8) {
    sprintf(
      "Sol de risco (%s, índice %.1f). Evite ficar no sol entre 10 da manhã e 4 da tarde. Use chapéu de abas largas, camisa de manga comprida, óculos escuros e protetor solar. Beba água toda hora, mesmo sem sede, e descanse na sombra.",
      nivel_uv, clima$uv_max
    )
  } else if (clima$uv_max >= 6) {
    sprintf(
      "Sol %s (índice %.1f). Proteja a pele com chapéu, camisa de manga comprida e protetor solar. Leve sempre garrafa de água para a roça.",
      nivel_uv, clima$uv_max
    )
  } else {
    sprintf(
      "Sol %s (índice %.1f). Mesmo mais fresco, beba água sempre e use chapéu durante o trabalho.",
      nivel_uv, clima$uv_max
    )
  }

  list(
    vento    = dica_vento,
    luz      = dica_luz,
    nivel_uv = nivel_uv,
    saude    = dica_saude,
    fala     = sprintf(
      "Previsão para os próximos cinco dias: %.0f milímetros de chuva, vento de até %.0f quilômetros por hora e sol classificado como %s, com índice %.1f. A temperatura vai ficar entre %.0f e %.0f graus. %s %s %s",
      clima$chuva_mm, clima$vento_max_kmh, nivel_uv, clima$uv_max,
      clima$temp_min, clima$temp_max, dica_vento, dica_luz, dica_saude
    )
  )
}

gerar_dica_ph <- function(ph, tipo = "agua") {
  if (is.na(ph)) return("")
  if (ph < 5.5) {
    if (tipo %in% c("agua", "aves")) {
      return("Água muito ácida (azeda). Pode corroer canos e atrapalhar as plantas ou animais. Bom filtrar antes de usar e corrigir a acidez.")
    } else {
      return("Terra muito ácida (azeda). A planta tem dificuldade de puxar a comida da terra. É hora de planejar o uso de calcário (ou cinza de madeira limpa em pouca quantidade).")
    }
  } else if (ph <= 6.5) {
    return("pH levemente ácido — ótimo para a maioria das plantas da roça (milho, feijão, mandioca e hortaliças). A planta consegue aproveitar bem a água e o adubo.")
  } else if (ph <= 7.5) {
    return("pH neutro (equilibrado). Água e terra muito boas! Excelente para regar a horta e dar água limpa para as abelhas, peixes e aves.")
  } else if (ph <= 8.5) {
    return("Água ou terra um pouco alcalina (amarga/salobra). Ainda dá para usar, mas observe se as folhas não ficam amareladas ou se a terra cria casca branca quando seca.")
  } else {
    return("Água ou terra muito alcalina (muito amarga/salobra). Risco de queimar as raízes das plantas e prejudicar animais. Evite usar sem tratamento.")
  }
}

carregar_historico <- function() {
  if (file.exists(ARQUIVO_HIST)) {
    df <- read.csv2(ARQUIVO_HIST, stringsAsFactors = FALSE) %>%
      mutate(data = as.Date(data))
    colunas_novas <- c("declividade_pct", "amonia_ppm", "nitrito_ppm", "nitrato_ppm", "condutividade_us", "chuva_local_mm")
    for (col in colunas_novas) {
      if (!col %in% names(df)) df[[col]] <- NA_real_
    }
    return(df)
  } else {
    df_init <- data.frame(
      id = c("rocado", "rocado", "rocado", "colmeia", "agua", "aves"),
      nome = c("Horta Anual", "Horta Anual", "Horta Anual",
               "Caixas de Abelha (Mel)", "Aquaponia / Recursos Hídricos",
               "Galinheiro / Aves"),
      tipo = c("rocado", "rocado", "rocado", "colmeia", "agua", "aves"),
      lat = c(-8.050306, -8.050306, -8.050306, -8.050212, -8.050395, -8.050460),
      lng = c(-34.949134, -34.949134, -34.949134, -34.949410, -34.949139, -34.949260),
      umidade_solo = c(48, 35, 22, NA, 68, NA),
      ph = c(6.1, 5.9, 5.8, 3.9, 6.9, 7.0),
      brix_umidade_mel = c(NA, NA, NA, 19.2, NA, NA),
      declividade_pct = c(14, 14, 14, 4, 2, 0),
      amonia_ppm = c(NA, NA, NA, NA, 0.2, NA),
      nitrito_ppm = c(NA, NA, NA, NA, 0.05, NA),
      nitrato_ppm = c(NA, NA, NA, NA, 25, NA),
      condutividade_us = c(NA, NA, NA, NA, 620, NA),
      chuva_local_mm = c(0, 2, 5, 5, 5, 5),
      data = as.Date(c(Sys.Date() - 14, Sys.Date() - 7, Sys.Date(), Sys.Date(), Sys.Date(), Sys.Date())),
      stringsAsFactors = FALSE
    )
    write.csv2(df_init, ARQUIVO_HIST, row.names = FALSE, fileEncoding = "UTF-8")
    return(df_init)
  }
}

gerar_diagnostico <- function(df_historico, chuva_5d, temp_max = 31) {
  df_historico %>%
    group_by(id) %>%
    slice_tail(n = 1) %>%
    ungroup() %>%
    rowwise() %>%
    mutate(
      status_cor = case_when(
        tipo == "rocado" & !is.na(umidade_solo) & umidade_solo < 30 & chuva_5d < 10 ~ "red",
        tipo == "rocado" & !is.na(declividade_pct) & declividade_pct > 12 & chuva_5d > 25 ~ "red",
        tipo == "rocado" & !is.na(umidade_solo) & umidade_solo < 45                 ~ "orange",
        tipo == "colmeia" & !is.na(brix_umidade_mel) & brix_umidade_mel >= 20       ~ "red",
        tipo == "colmeia" & !is.na(brix_umidade_mel) & brix_umidade_mel >= 18.5     ~ "orange",
        tipo == "agua" & ((!is.na(amonia_ppm) & amonia_ppm >= 1.0) | (!is.na(nitrito_ppm) & nitrito_ppm >= 0.5)) ~ "red",
        tipo == "agua" & ((!is.na(amonia_ppm) & amonia_ppm >= 0.25) | (!is.na(nitrito_ppm) & nitrito_ppm >= 0.1) | ph < 5.5 | ph > 8.5) ~ "orange",
        tipo == "aves" & (ph < 6.0 | ph > 8.0)                                      ~ "orange",
        tipo == "aves" & temp_max >= 33                                             ~ "orange",
        TRUE                                                                        ~ "green"
      ),
      status_label = case_when(
        status_cor == "red"    ~ "ALERTA | CUIDADO AGORA",
        status_cor == "orange" ~ "ATENÇÃO | FICAR DE OLHO",
        TRUE                   ~ "TUDO CERTO"
      ),
      mensagem_voz = case_when(
        tipo == "rocado" & !is.na(declividade_pct) & declividade_pct > 12 & chuva_5d > 25 ~
          sprintf("Atenção em %s. O terreno é de ladeira e vai chover %.0f milímetros. Não revire a terra agora e cubra o chão com palha para a água não levar o solo.", nome, chuva_5d),
        tipo == "rocado" & status_cor == "red" ~
          sprintf("Atenção em %s. A terra está muito seca, com %d por cento de água, e vai chover pouco nos próximos cinco dias. Não adube agora e regue pela manhã cedo.", nome, round(umidade_solo)),
        tipo == "rocado" & status_cor == "orange" ~
          sprintf("Fique de olho em %s. A terra está com %d por cento de umidade. Coloque palha no chão para segurar a água.", nome, round(umidade_solo)),
        tipo == "rocado" & status_cor == "green" ~
          sprintf("Tudo certo em %s. A terra está com boa umidade, %d por cento.", nome, round(umidade_solo)),
        tipo == "colmeia" & status_cor == "red" ~
          sprintf("Atenção com o mel em %s. Ele ainda está muito aguado, com %.1f por cento, e pode azedar. Não colha hoje.", nome, brix_umidade_mel),
        tipo == "colmeia" & status_cor == "orange" ~
          sprintf("O mel em %s está quase pronto para colher, com %.1f por cento de umidade. Espere um dia de sol firme.", nome, brix_umidade_mel),
        tipo == "colmeia" & status_cor == "green" ~
          sprintf("Mel no ponto em %s! Umidade em %.1f por cento. Boa hora para colher.", nome, brix_umidade_mel),
        tipo == "agua" & status_cor == "red" ~
          sprintf("Alerta na água em %s! Amônia em %.2f ou nitrito em %.2f mg/L. Troque parte da água agora e cheque o biofiltro para proteger os peixes.",
                  nome, ifelse(is.na(amonia_ppm), 0, amonia_ppm), ifelse(is.na(nitrito_ppm), 0, nitrito_ppm)),
        tipo == "agua" & status_cor == "orange" ~
          sprintf("Atenção com a água em %s. pH em %.1f, amônia em %.2f e nitrito em %.2f mg/L. Observe o biofiltro e reduza a ração por 24 horas.",
                  nome, ph, ifelse(is.na(amonia_ppm), 0, amonia_ppm), ifelse(is.na(nitrito_ppm), 0, nitrito_ppm)),
        tipo == "agua" ~
          sprintf("A água em %s está equilibrada! pH em %.1f, amônia em %.2f, nitrito em %.2f e nitrato em %.0f mg/L.",
                  nome, ph, ifelse(is.na(amonia_ppm), 0, amonia_ppm), ifelse(is.na(nitrito_ppm), 0, nitrito_ppm), ifelse(is.na(nitrato_ppm), 0, nitrato_ppm)),
        tipo == "aves" & temp_max >= 33 ~
          sprintf("Atenção em %s. Calor alto previsto (%.0f graus). Garanta água fresca na sombra e boa ventilação no galinheiro.", nome, temp_max),
        tipo == "aves" & status_cor == "orange" ~
          sprintf("Fique de olho na água de %s. O pH está em %.1f. %s", nome, ph, gerar_dica_ph(ph, "aves")),
        tipo == "aves" ~
          sprintf("Tudo certo em %s. Água equilibrada com pH %.1f e temperatura dentro do esperado para as aves.", nome, ph),
        TRUE ~
          sprintf("Tudo certo em %s.", nome)
      )
    ) %>%
    ungroup()
}

# ==============================================================================
# 2. VISUAL — BUSINESS FUTURISTA (ESCURO, LIMPO) COM LOGO OFICIAL
# ==============================================================================

tema_futurista <- bs_theme(
  version = 5,
  bg = "#070b0f",
  fg = "#e6edf3",
  primary = "#00f5a0",
  secondary = "#16202a",
  success = "#00f5a0",
  info = "#00d9f5",
  warning = "#ffb703",
  danger = "#ff4d6d",
  base_font = font_google("Inter"),
  heading_font = font_google("Space Grotesk")
)

ui <- page_navbar(
  title = tags$div(
    style = "display: flex; align-items: center; gap: 10px;",
    tags$img(
      src = "https://lellamelipona.github.io/etnobiotech/logo.png",
      style = "height: 34px; width: 34px; object-fit: cover; border-radius: 50%; border: 1px solid #00f5a0;"
    ),
    tags$span(
      style = "font-family: 'Space Grotesk', sans-serif; font-weight: 700; letter-spacing: 1.5px; color: #00f5a0;",
      "ETNOBIOTECH ",
      tags$span(style = "color: #8b949e; font-size: 11px; font-weight: 400;", "v6.7 | BNDES Garagem")
    )
  ),
  bg = "#0b1117",
  theme = tema_futurista,
  header = tags$head(
    tags$script(HTML("
      var vozesDisponiveis = [];
      function carregarVozes() {
        if ('speechSynthesis' in window) {
          vozesDisponiveis = window.speechSynthesis.getVoices().filter(function(v) {
            return v.lang && v.lang.toLowerCase().indexOf('pt') === 0;
          });
          if (window.Shiny && vozesDisponiveis.length > 0) {
            var opcoes = vozesDisponiveis.map(function(v) { return v.name; });
            Shiny.setInputValue('vozes_pt_lista', opcoes);
          }
        }
      }
      if ('speechSynthesis' in window) {
        carregarVozes();
        window.speechSynthesis.onvoiceschanged = carregarVozes;
      }
      $(document).on('shiny:connected', function() { carregarVozes(); });
      function falarTexto(payload) {
        if (!('speechSynthesis' in window)) {
          alert('Seu aparelho não tem leitura em áudio.');
          return;
        }
        window.speechSynthesis.cancel();
        var texto = (typeof payload === 'string') ? payload : payload.texto;
        var nomeVoz = (typeof payload === 'object' && payload.voz) ? payload.voz : null;
        var rate = (typeof payload === 'object' && payload.rate) ? payload.rate : 0.88;
        var pitch = (typeof payload === 'object' && payload.pitch) ? payload.pitch : 1.0;
        var msg = new SpeechSynthesisUtterance(texto);
        msg.lang = 'pt-BR'; msg.rate = rate; msg.pitch = pitch;
        if (nomeVoz) {
          var escolhida = vozesDisponiveis.find(function(v) { return v.name === nomeVoz; });
          if (escolhida) { msg.voice = escolhida; msg.lang = escolhida.lang; }
        }
        window.speechSynthesis.speak(msg);
      }
      function pararTexto() {
        if ('speechSynthesis' in window) { window.speechSynthesis.cancel(); }
      }
      Shiny.addCustomMessageHandler('tocar_audio', function(payload) { falarTexto(payload); });
      Shiny.addCustomMessageHandler('parar_audio', function(x) { pararTexto(); });
    ")),
    tags$style(HTML("
      body { background: radial-gradient(circle at top right, #0e1e26 0%, #070b0f 45%, #05080b 100%) fixed !important; color: #e6edf3; }
      .navbar { border-bottom: 1px solid rgba(0, 245, 160, 0.25) !important; backdrop-filter: blur(12px); }
      .navbar-toggler { border: 1px solid rgba(0, 245, 160, 0.6) !important; padding: 6px 10px; }
      .navbar-toggler-icon { background-image: url(\"data:image/svg+xml,%3csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 30 30'%3e%3cpath stroke='%2300f5a0' stroke-linecap='round' stroke-miterlimit='10' stroke-width='2.5' d='M4 7h22M4 15h22M4 23h22'/%3e%3c/svg%3e\") !important; }
      .nav-link { text-transform: uppercase; font-size: 12px; letter-spacing: 1px; font-weight: 600; color: #8b949e !important; }
      .nav-link.active { color: #00f5a0 !important; border-bottom: 2px solid #00f5a0; }
      .card { background: rgba(13, 20, 28, 0.72) !important; border: 1px solid rgba(255, 255, 255, 0.08) !important; border-radius: 12px !important; backdrop-filter: blur(14px); box-shadow: 0 8px 32px rgba(0, 0, 0, 0.35); }
      .card-header { background: rgba(255, 255, 255, 0.02) !important; border-bottom: 1px solid rgba(255, 255, 255, 0.08) !important; font-size: 12px; letter-spacing: 1.1px; text-transform: uppercase; color: #00d9f5; }
      .btn-tech { width: 100%; padding: 13px 16px; font-size: 13px; font-weight: 600; letter-spacing: 0.8px; text-transform: uppercase; border-radius: 8px; margin-bottom: 10px; border: 1px solid rgba(0, 245, 160, 0.35); background: rgba(0, 245, 160, 0.08); color: #00f5a0; transition: all 0.2s ease; }
      .btn-tech:hover { background: #00f5a0; color: #070b0f; box-shadow: 0 0 18px rgba(0, 245, 160, 0.45); }
      .btn-tech-cyan { border-color: rgba(0, 217, 245, 0.35); background: rgba(0, 217, 245, 0.08); color: #00d9f5; }
      .btn-tech-cyan:hover { background: #00d9f5; color: #070b0f; box-shadow: 0 0 18px rgba(0, 217, 245, 0.45); }
      .btn-tech-danger { border-color: rgba(255, 77, 109, 0.35); background: rgba(255, 77, 109, 0.08); color: #ff4d6d; }
      .btn-tech-danger:hover { background: #ff4d6d; color: #070b0f; }
      .btn-tech-outline { border-color: rgba(255, 255, 255, 0.18); background: rgba(255, 255, 255, 0.03); color: #e6edf3; }
      .status-panel { border-radius: 12px; padding: 18px 20px; margin-bottom: 12px; background: rgba(13, 20, 28, 0.85); border: 1px solid rgba(255,255,255,0.1); }
      .status-pill { display: inline-block; padding: 4px 10px; border-radius: 20px; font-size: 11px; font-weight: 700; letter-spacing: 0.8px; text-transform: uppercase; margin-bottom: 8px; }
      .kpi-card { background: rgba(13, 20, 28, 0.72); border: 1px solid rgba(255, 255, 255, 0.08); border-top: 2px solid #00f5a0; border-radius: 10px; padding: 16px; margin-bottom: 12px; }
      .kpi-label { font-size: 11px; letter-spacing: 1px; text-transform: uppercase; color: #8b949e; margin-bottom: 6px; }
      .kpi-value { font-family: 'Space Grotesk', sans-serif; font-size: 26px; font-weight: 700; color: #e6edf3; margin: 0; }
      .kpi-sub { background: rgba(13, 20, 28, 0.55); border: 1px solid rgba(255, 255, 255, 0.07); border-left: 3px solid #00d9f5; border-radius: 8px; padding: 12px 14px; margin-bottom: 12px; }
      .badge-live { display: inline-flex; align-items: center; gap: 8px; background: rgba(0, 245, 160, 0.08); border: 1px solid rgba(0, 245, 160, 0.3); color: #00f5a0; padding: 5px 12px; border-radius: 20px; font-size: 11px; letter-spacing: 0.8px; text-transform: uppercase; margin-bottom: 12px; }
      .bloco-tecnico { border-radius: 8px; padding: 14px 16px; margin-bottom: 10px; background: rgba(255, 255, 255, 0.025); border-left: 3px solid #00f5a0; font-size: 14px; line-height: 1.55; }
      .legenda-mapa { display: flex; gap: 16px; flex-wrap: wrap; font-size: 12px; color: #c9d1d9; margin-top: 8px; }
      .table { color: #e6edf3 !important; font-size: 13px; }
      .table thead th { color: #00d9f5; text-transform: uppercase; font-size: 11px; letter-spacing: 0.8px; border-bottom: 1px solid rgba(255,255,255,0.12) !important; }
      .table td { border-bottom: 1px solid rgba(255,255,255,0.06) !important; }
    "))
  ),

  # ABA 1: MINHA ROÇA
  nav_panel(
    title = "Minha Roça",
    uiOutput("badge_conexao"),
    fluidRow(
      column(
        width = 7,
        card(
          card_header("Mapa da Propriedade — Toque nos pontos para ouvir"),
          leafletOutput("mapa_propriedade", height = "495px"),
          div(
            class = "legenda-mapa",
            span(icon("circle", style = "color:#00f5a0;"), " Verde: Tudo certo"),
            span(icon("circle", style = "color:#ffb703;"), " Laranja: Ficar de olho"),
            span(icon("circle", style = "color:#ff4d6d;"), " Vermelho: Cuidado agora")
          )
        )
      ),
      column(
        width = 5,
        uiOutput("cartao_selecionado"),
        uiOutput("painel_uv_executivo"),
        uiOutput("seletor_voz"),
        fluidRow(
          column(8, actionButton("btn_ouvir", "Ouvir esta área", class = "btn-tech", icon = icon("volume-high"))),
          column(4, actionButton("btn_parar", "Parar", class = "btn-tech btn-tech-danger", icon = icon("stop")))
        ),
        actionButton("btn_chuva", "Ouvir previsão de chuva e sol", class = "btn-tech btn-tech-cyan", icon = icon("cloud-sun")),
        uiOutput("btn_whatsapp"),
        actionButton("btn_gravar", "Falar o que vi na roça (Em breve)", class = "btn-tech btn-tech-outline", icon = icon("microphone")),
        uiOutput("aviso_voz")
      )
    )
  ),

  # ABA 2: ANOTAR MEDIÇÃO (COM KIT LAB ITINERANTE)
  nav_panel(
    title = "Anotar Medição",
    layout_sidebar(
      sidebar = sidebar(
        title = "Kit Lab — Nova Anotação",
        bg = "#0b1117",
        textInput("in_nome", "Nome do lugar:", value = "Aquaponia / Recursos Hídricos"),
        selectInput("in_tipo", "Cadeia produtiva / Área:", choices = c(
          "Horta / SAF" = "rocado",
          "Caixas de Abelha (Mel)" = "colmeia",
          "Aquaponia / Recursos Hídricos" = "agua",
          "Aves / Quintal Produtivo" = "aves"
        )),
        conditionalPanel(
          condition = "input.in_tipo == 'rocado'",
          sliderInput("in_umidade", "Umidade da terra (%):", min = 5, max = 95, value = 22),
          sliderInput("in_decliv", "Inclinação / Ladeira (%):", min = 0, max = 45, value = 14)
        ),
        conditionalPanel(
          condition = "input.in_tipo == 'colmeia'",
          sliderInput("in_brix", "Umidade do mel (%):", min = 15, max = 25, value = 19.2, step = 0.2)
        ),
        conditionalPanel(
          condition = "input.in_tipo == 'agua'",
          numericInput("in_amonia", "Amônia NH3/NH4 (mg/L):", value = 0.20, min = 0, max = 10, step = 0.05),
          numericInput("in_nitrito", "Nitrito NO2 (mg/L):", value = 0.05, min = 0, max = 5, step = 0.05),
          numericInput("in_nitrato", "Nitrato NO3 (mg/L):", value = 25, min = 0, max = 200, step = 5),
          numericInput("in_cond", "Condutividade CE (µS/cm):", value = 620, min = 0, max = 5000, step = 10)
        ),
        sliderInput("in_ph", "Acidez / pH:", min = 3.5, max = 9.0, value = 6.9, step = 0.1),
        numericInput("in_chuva_local", "Pluviômetro local (mm):", value = 0, min = 0, max = 300, step = 1),
        hr(),
        p(style = "font-size: 12px; color: #8b949e;", "Toque no mapa ao lado para marcar o lugar:"),
        numericInput("in_lat", "Latitude:", value = -8.050395, step = 0.0005),
        numericInput("in_lng", "Longitude:", value = -34.949139, step = 0.0005),
        actionButton("btn_salvar_kit", "Salvar Medição", class = "btn-tech", icon = icon("floppy-disk"))
      ),
      card(
        card_header("Toque no mapa para escolher o lugar (SAFe-UFPE)"),
        leafletOutput("mapa_coleta", height = "430px"),
        uiOutput("feedback_kit")
      )
    )
  ),

  # ABA 3: PAINEL DO GESTOR
  nav_panel(
    title = "Painel do Gestor",
    fluidRow(
      column(3, div(class = "kpi-card", div(class = "kpi-label", "Lugares Cuidados"), div(class = "kpi-value", textOutput("kpi_total")))),
      column(3, div(class = "kpi-card", style = "border-top-color: #ff4d6d;", div(class = "kpi-label", "Precisam de Ajuda"), div(class = "kpi-value", style = "color: #ff4d6d;", textOutput("kpi_criticos")))),
      column(3, div(class = "kpi-card", style = "border-top-color: #ffb703;", div(class = "kpi-label", "Ficar de Olho"), div(class = "kpi-value", style = "color: #ffb703;", textOutput("kpi_atencao")))),
      column(3, div(class = "kpi-card", style = "border-top-color: #00d9f5;", div(class = "kpi-label", "Chuva (5 dias)"), div(class = "kpi-value", style = "color: #00d9f5;", textOutput("kpi_chuva"))))
    ),
    fluidRow(
      column(2, div(class = "kpi-sub", div(class = "kpi-label", "Força do Sol"), strong(textOutput("kpi_luz")))),
      column(2, div(class = "kpi-sub", div(class = "kpi-label", "Vento Máx."), strong(textOutput("kpi_vento")))),
      column(3, div(class = "kpi-sub", div(class = "kpi-label", "Calor (Mín / Máx)"), strong(textOutput("kpi_temp")))),
      column(2, div(class = "kpi-sub", div(class = "kpi-label", "Seca/Dia (ET0)"), strong(textOutput("kpi_et0")))),
      column(3, div(class = "kpi-sub", style = "border-left-color: #ffb703;", div(class = "kpi-label", "Risco de Sol (UV)"), strong(textOutput("kpi_uv"))))
    ),
    uiOutput("card_dicas_lavoura"),
    card(
      style = "margin-bottom: 12px;",
      card_header("Mapa Geral dos Pontos Monitorados (SAFe-UFPE)"),
      leafletOutput("mapa_gestor", height = "380px")
    ),
    fluidRow(
      column(
        width = 6,
        card(card_header("Histórico de Água na Terra"), plotOutput("grafico_umidade", height = "300px"))
      ),
      column(
        width = 6,
        card(
          card_header(
            div(
              style = "display: flex; justify-content: space-between; align-items: center; gap: 8px; flex-wrap: wrap;",
              "Relatório ATER / PNAE",
              div(
                style = "display: flex; gap: 6px;",
                downloadButton("baixar_csv", "Planilha CSV", class = "btn btn-sm btn-outline-success"),
                downloadButton("baixar_docx", "Texto Word", class = "btn btn-sm btn-outline-info")
              )
            )
          ),
          tableOutput("tabela_gestor")
        )
      )
    )
  ),

  # ABA 4: INSETOS E ABELHAS
  nav_panel(
    title = "Insetos e Abelhas",
    fluidRow(
      column(
        width = 5,
        card(
          card_header("Foto tirada na roça"),
          fileInput("foto_praga", "Escolha ou tire uma foto:", accept = c("image/png", "image/jpeg", "image/jpg"),
                    buttonLabel = "Abrir câmera / fotos", placeholder = "Nenhuma foto ainda"),
          uiOutput("preview_foto"),
          hr(),
          selectInput("sel_praga", "Qual bichinho ou problema você quer ver?", choices = setNames(banco_pragas$id, banco_pragas$nome)),
          actionButton("btn_ouvir_praga", "Ouvir explicação", class = "btn-tech", icon = icon("volume-high"))
        )
      ),
      column(width = 7, uiOutput("ficha_praga"))
    )
  ),

  # ABA 5: ESG & MÓDULO 16m² (PROJETO AMAOSAHF)
  nav_panel(
    title = "ESG & Módulo 16m²",
    fluidRow(
      column(
        width = 4,
        card(
          card_header("Calculadora Financeira ESG (AMAOSAHF)"),
          numericInput("fin_receita", "Receita Operacional do Ciclo (R$):", value = 2000, min = 0, step = 50),
          numericInput("fin_cv", "Custos Variáveis (R$):", value = 325.87, min = 0, step = 10),
          numericInput("fin_cf", "Custos Fixos (R$):", value = 226.62, min = 0, step = 10),
          numericInput("fin_inv", "Investimento Total do Módulo (R$):", value = 10900, min = 1, step = 100),
          numericInput("fin_ciclos", "Ciclos por ano:", value = 4, min = 1, max = 12),
          hr(),
          numericInput("agua_area", "Área de captação (m²):", value = 16, min = 1),
          numericInput("agua_cisterna", "Capacidade cisterna vertical (L):", value = 1500, min = 100),
          actionButton("btn_ouvir_esg", "Ouvir resumo ESG", class = "btn-tech btn-tech-cyan", icon = icon("volume-high"))
        )
      ),
      column(
        width = 8,
        fluidRow(
          column(4, div(class = "kpi-card", div(class = "kpi-label", "Margem de Contribuição"), div(class = "kpi-value", style = "color:#00f5a0;", textOutput("kpi_mc")))),
          column(4, div(class = "kpi-card", div(class = "kpi-label", "Lucro Líquido"), div(class = "kpi-value", style = "color:#00f5a0;", textOutput("kpi_ll")))),
          column(4, div(class = "kpi-card", style = "border-top-color:#00d9f5;", div(class = "kpi-label", "Ponto de Equilíbrio"), div(class = "kpi-value", style = "color:#00d9f5;", textOutput("kpi_pe"))))
        ),
        fluidRow(
          column(4, div(class = "kpi-card", style = "border-top-color:#00d9f5;", div(class = "kpi-label", "Lucratividade"), div(class = "kpi-value", style = "color:#00d9f5;", textOutput("kpi_lucrat")))),
          column(4, div(class = "kpi-card", style = "border-top-color:#00d9f5;", div(class = "kpi-label", "Rentabilidade"), div(class = "kpi-value", style = "color:#00d9f5;", textOutput("kpi_rentab")))),
          column(4, div(class = "kpi-card", div(class = "kpi-label", "Retorno (PRI)"), div(class = "kpi-value", style = "color:#00f5a0;", textOutput("kpi_pri"))))
        ),
        card(
          style = "margin-bottom: 12px;",
          card_header("Balanço Hídrico — Cisterna Vertical (Chuva 5 dias ao vivo)"),
          uiOutput("box_agua_esg")
        ),
        card(
          card_header(
            div(
              style = "display: flex; justify-content: space-between; align-items: center;",
              "Matriz Lógica ESG (ONU / BID / TCU)",
              downloadButton("baixar_csv_esg", "Baixar CSV", class = "btn btn-sm btn-outline-success")
            )
          ),
          tableOutput("tabela_matriz_esg")
        )
      )
    )
  )
)

# ==============================================================================
# 3. SERVIDOR
# ==============================================================================

server <- function(input, output, session) {

  clima_atual   <- buscar_clima_completo()
  rv_clima      <- reactiveVal(clima_atual)
  chuva_5d      <- reactiveVal(clima_atual$chuva_mm)
  status_online <- reactiveVal(clima_atual$online)
  rv_historico  <- reactiveVal(carregar_historico())
  ponto_ativo   <- reactiveVal("rocado")
  rv_cache_fotos <- reactiveVal(list())

  output$seletor_voz <- renderUI({
    req(input$vozes_pt_lista)
    div(
      style = "margin-bottom: 10px;",
      selectInput("voz_escolhida", label = tags$span(style = "font-size: 11px; text-transform: uppercase; color: #8b949e;", "Voz da locução:"),
                  choices = input$vozes_pt_lista, width = "100%")
    )
  })

  falar <- function(texto) {
    session$sendCustomMessage("tocar_audio", list(
      texto = texto, voz = input$voz_escolhida, rate = 0.88, pitch = 1.0
    ))
  }

  dados_avaliados <- reactive({
    gerar_diagnostico(rv_historico(), chuva_5d(), rv_clima()$temp_max)
  })

  output$badge_conexao <- renderUI({
    c <- rv_clima()
    dicas <- gerar_texto_clima_lavoura(c)
    if (status_online()) {
      div(class = "badge-live", icon("circle", class = "fa-2xs"),
          sprintf("AO VIVO (SAFe-UFPE) | CHUVA %.0f MM | VENTO %.0f KM/H | SOL %s (UV %.1f) | %.0f–%.0f °C",
                  c$chuva_mm, c$vento_max_kmh, dicas$nivel_uv, c$uv_max, c$temp_min, c$temp_max))
    } else {
      div(class = "badge-live", style = "color:#ffb703; border-color:rgba(255,183,3,0.4);",
          icon("triangle-exclamation"), "MODO OFFLINE — DADOS DE REFERÊNCIA")
    }
  })

  # MAPA 1: MINHA ROÇA (SATÉLITE + MAPA DE RUA, SEM API KEY)
  output$mapa_propriedade <- renderLeaflet({
    df <- dados_avaliados()
    leaflet(df) %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satélite") %>%
      addProviderTiles(providers$OpenStreetMap, group = "Mapa de Rua") %>%
      addCircleMarkers(
        lng = ~lng, lat = ~lat, layerId = ~id,
        color = ~ifelse(status_cor == "red", "#ff4d6d", ifelse(status_cor == "orange", "#ffb703", "#00f5a0")),
        radius = 12, fillOpacity = 0.9, stroke = TRUE, weight = 2,
        label = ~paste0(nome, " — ", status_label)
      ) %>%
      addLayersControl(
        baseGroups = c("Satélite", "Mapa de Rua"),
        options = layersControlOptions(collapsed = FALSE)
      )
  })

  observeEvent(input$mapa_propriedade_marker_click, {
    ponto_ativo(input$mapa_propriedade_marker_click$id)
  })

  output$cartao_selecionado <- renderUI({
    df <- dados_avaliados()
    sel <- df %>% filter(id == ponto_ativo())
    if (nrow(sel) == 0) sel <- df[1, ]
    cor_hex <- ifelse(sel$status_cor == "red", "#ff4d6d", ifelse(sel$status_cor == "orange", "#ffb703", "#00f5a0"))
    div(
      class = "status-panel",
      style = sprintf("border-left: 4px solid %s;", cor_hex),
      span(class = "status-pill", style = sprintf("background:%s22; color:%s; border:1px solid %s;", cor_hex, cor_hex, cor_hex), sel$status_label),
      h4(style = "margin:4px 0 8px 0;", sel$nome),
      p(style = "font-size:13px; color:#c9d1d9; margin:0;", sel$mensagem_voz)
    )
  })

  output$painel_uv_executivo <- renderUI({
    c <- rv_clima()
    dicas <- gerar_texto_clima_lavoura(c)
    div(class = "bloco-tecnico", style = "border-left-color:#ffb703;",
        strong(style = "color:#ffb703;", paste("Saúde no Sol:", dicas$nivel_uv)), br(), dicas$saude)
  })

  observeEvent(input$btn_ouvir, {
    sel <- dados_avaliados() %>% filter(id == ponto_ativo())
    if (nrow(sel) > 0) falar(sel$mensagem_voz[1])
  })

  observeEvent(input$btn_parar, {
    session$sendCustomMessage("parar_audio", TRUE)
  })

  observeEvent(input$btn_chuva, {
    falar(gerar_texto_clima_lavoura(rv_clima())$fala)
  })

  output$btn_whatsapp <- renderUI({
    sel <- dados_avaliados() %>% filter(id == ponto_ativo())
    if (nrow(sel) == 0) return(NULL)
    txt <- URLencode(paste0("Relatório EtnobioTech — ", sel$nome, " (", sel$status_label, "): ", sel$mensagem_voz), reserved = TRUE)
    tags$a(href = paste0("https://wa.me/?text=", txt), target = "_blank",
           class = "btn btn-tech btn-tech-outline", icon("whatsapp"), " Enviar no WhatsApp")
  })

  output$aviso_voz <- renderUI({
    if (input$btn_gravar > 0) {
      p(style = "font-size:12px; color:#8b949e;", "Registro por voz disponível na próxima versão com armazenamento em nuvem.")
    }
  })

  # MAPA 2: ANOTAR MEDIÇÃO (SATÉLITE + MAPA DE RUA, SEM API KEY)
  output$mapa_coleta <- renderLeaflet({
    leaflet() %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satélite") %>%
      addProviderTiles(providers$OpenStreetMap, group = "Mapa de Rua") %>%
      setView(lng = -34.949134, lat = -8.050306, zoom = 18) %>%
      addMarkers(lng = input$in_lng, lat = input$in_lat) %>%
      addLayersControl(
        baseGroups = c("Satélite", "Mapa de Rua"),
        options = layersControlOptions(collapsed = FALSE)
      )
  })

  observeEvent(input$mapa_coleta_click, {
    updateNumericInput(session, "in_lat", value = round(input$mapa_coleta_click$lat, 6))
    updateNumericInput(session, "in_lng", value = round(input$mapa_coleta_click$lng, 6))
  })

  observeEvent(input$btn_salvar_kit, {
    novo <- data.frame(
      id = paste0(input$in_tipo, "_", as.integer(Sys.time())),
      nome = input$in_nome,
      tipo = input$in_tipo,
      lat = input$in_lat,
      lng = input$in_lng,
      umidade_solo = ifelse(input$in_tipo == "rocado", input$in_umidade, NA_real_),
      ph = input$in_ph,
      brix_umidade_mel = ifelse(input$in_tipo == "colmeia", input$in_brix, NA_real_),
      declividade_pct = ifelse(input$in_tipo == "rocado", input$in_decliv, 0),
      amonia_ppm = ifelse(input$in_tipo == "agua", input$in_amonia, NA_real_),
      nitrito_ppm = ifelse(input$in_tipo == "agua", input$in_nitrito, NA_real_),
      nitrato_ppm = ifelse(input$in_tipo == "agua", input$in_nitrato, NA_real_),
      condutividade_us = ifelse(input$in_tipo == "agua", input$in_cond, NA_real_),
      chuva_local_mm = input$in_chuva_local,
      data = Sys.Date(),
      stringsAsFactors = FALSE
    )
    df_novo <- bind_rows(rv_historico(), novo)
    rv_historico(df_novo)
    write.csv2(df_novo, ARQUIVO_HIST, row.names = FALSE, fileEncoding = "UTF-8")
    output$feedback_kit <- renderUI({
      div(class = "bloco-tecnico", style = "margin-top:10px;",
          strong(style = "color:#00f5a0;", "Medição salva com sucesso!"), " Já aparece no mapa, no diagnóstico e nos relatórios.")
    })
  })

  output$kpi_total    <- renderText({ nrow(dados_avaliados()) })
  output$kpi_criticos <- renderText({ sum(dados_avaliados()$status_cor == "red") })
  output$kpi_atencao  <- renderText({ sum(dados_avaliados()$status_cor == "orange") })
  output$kpi_chuva    <- renderText({ paste0(rv_clima()$chuva_mm, " mm") })
  output$kpi_luz      <- renderText({ paste0(rv_clima()$radiacao_mj, " MJ/m²") })
  output$kpi_vento    <- renderText({ paste0(rv_clima()$vento_max_kmh, " km/h") })
  output$kpi_temp     <- renderText({ sprintf("%.0f / %.0f °C", rv_clima()$temp_min, rv_clima()$temp_max) })
  output$kpi_et0      <- renderText({ paste0(rv_clima()$et0_mm, " mm") })
  output$kpi_uv       <- renderText({ paste(rv_clima()$uv_max, "—", gerar_texto_clima_lavoura(rv_clima())$nivel_uv) })

  output$card_dicas_lavoura <- renderUI({
    d <- gerar_texto_clima_lavoura(rv_clima())
    div(class = "bloco-tecnico", strong("Recomendações de manejo: "), d$vento, " ", d$luz)
  })

  # MAPA 3: PAINEL DO GESTOR (SATÉLITE + MAPA DE RUA, SEM API KEY)
  output$mapa_gestor <- renderLeaflet({
    df <- dados_avaliados()
    leaflet(df) %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Satélite") %>%
      addProviderTiles(providers$OpenStreetMap, group = "Mapa de Rua") %>%
      addCircleMarkers(
        lng = ~lng, lat = ~lat,
        color = ~ifelse(status_cor == "red", "#ff4d6d", ifelse(status_cor == "orange", "#ffb703", "#00f5a0")),
        radius = 10, fillOpacity = 0.9, stroke = TRUE, weight = 2,
        label = ~paste0(nome, " (", status_label, ")")
      ) %>%
      addLayersControl(
        baseGroups = c("Satélite", "Mapa de Rua"),
        options = layersControlOptions(collapsed = FALSE)
      )
  })

  output$grafico_umidade <- renderPlot({
    df <- rv_historico() %>% filter(!is.na(umidade_solo))
    ggplot(df, aes(x = data, y = umidade_solo, color = nome)) +
      geom_line(linewidth = 1.2) + geom_point(size = 3) +
      theme_minimal(base_size = 12) +
      theme(
        plot.background = element_rect(fill = "#0d141c", color = NA),
        panel.background = element_rect(fill = "#0d141c", color = NA),
        text = element_text(color = "#e6edf3"),
        axis.text = element_text(color = "#8b949e"),
        legend.position = "bottom"
      ) +
      labs(x = "Data", y = "Umidade da terra (%)", color = "Área")
  })

  output$tabela_gestor <- renderTable({
    dados_avaliados() %>%
      mutate(Cadeia = rotulo_tipo(tipo)) %>%
      select(Nome = nome, Cadeia, Status = status_label, pH = ph, `Amônia` = amonia_ppm, `Nitrito` = nitrito_ppm)
  })

  output$baixar_csv <- downloadHandler(
    filename = function() { paste0("relatorio_ater_pnae_", Sys.Date(), ".csv") },
    content = function(file) { write.csv2(dados_avaliados(), file, row.names = FALSE, fileEncoding = "UTF-8") }
  )

  # RELATÓRIO WORD PROFISSIONAL (ATER / PNAE + ESG + KIT LAB)
  output$baixar_docx <- downloadHandler(
    filename = function() {
      paste0("Relatorio_Tecnico_EtnobioTech_ATER_PNAE_", format(Sys.Date(), "%Y-%m-%d"), ".docx")
    },
    content = function(file) {
      df_rel <- dados_avaliados() %>%
        mutate(Cadeia = rotulo_tipo(tipo)) %>%
        select(
          `Área Monitorada` = nome,
          `Cadeia Produtiva` = Cadeia,
          `Situação` = status_label,
          `pH` = ph,
          `Amônia (mg/L)` = amonia_ppm,
          `Nitrito (mg/L)` = nitrito_ppm,
          `Nitrato (mg/L)` = nitrato_ppm,
          `Chuva Local (mm)` = chuva_local_mm,
          `Diagnóstico e Recomendação Técnica` = mensagem_voz
        )

      c <- rv_clima()
      dicas <- gerar_texto_clima_lavoura(c)
      vol_agua <- input$agua_area * c$chuva_mm

      total_pts   <- nrow(df_rel)
      qtd_alerta  <- sum(dados_avaliados()$status_cor == "red")
      qtd_atencao <- sum(dados_avaliados()$status_cor == "orange")
      qtd_ok      <- sum(dados_avaliados()$status_cor == "green")

      doc <- read_docx() %>%
        body_add_par("RELATÓRIO TÉCNICO — ETNOBIOTECH", style = "heading 1") %>%
        body_add_par("Assistência Técnica e Extensão Rural (ATER) | Apoio ao PNAE", style = "heading 2") %>%
        body_add_par(sprintf(
          "Emissão: %s  |  Referência: SAFe-UFPE (Recife / Jaboatão dos Guararapes – PE)",
          format(Sys.Date(), "%d/%m/%Y")
        )) %>%
        body_add_par("") %>%

        body_add_par("1. Resumo Executivo e Condições Climáticas (5 dias)", style = "heading 2") %>%
        body_add_par(sprintf(
          "Pontos monitorados: %d  |  Alerta: %d  |  Atenção: %d  |  Tudo certo: %d",
          total_pts, qtd_alerta, qtd_atencao, qtd_ok
        )) %>%
        body_add_par(sprintf(
          "Previsão Open-Meteo: Chuva acumulada de %.1f mm | Vento máx.: %.0f km/h | Temperatura: %.0f–%.0f °C | Índice UV: %.1f (%s).",
          c$chuva_mm, c$vento_max_kmh, c$temp_min, c$temp_max, c$uv_max, dicas$nivel_uv
        )) %>%
        body_add_par(paste("Orientação de saúde no campo:", dicas$saude)) %>%
        body_add_par("") %>%

        body_add_par("2. Diagnóstico por Cadeia Produtiva (Kit Lab Itinerante)", style = "heading 2") %>%
        body_add_table(value = df_rel, style = "table_template") %>%
        body_add_par("") %>%

        body_add_par("3. Sustentabilidade Hídrica — Módulo 16 m² ESG", style = "heading 2") %>%
        body_add_par(sprintf(
          "Com a previsão de %.1f mm de chuva em área de captação de %.0f m², estima-se potencial de %.0f L captáveis na cisterna vertical de %.0f L.",
          c$chuva_mm, input$agua_area, vol_agua, input$agua_cisterna
        )) %>%
        body_add_par("") %>%

        body_add_par("4. Validação e Assinaturas", style = "heading 2") %>%
        body_add_par("Observações de campo: ___________________________________________________________") %>%
        body_add_par("_______________________________________________________________________________") %>%
        body_add_par("") %>%
        body_add_par("____________________________________          ____________________________________") %>%
        body_add_par("Responsável Técnico (ATER)                          Produtor(a) / Representante Familiar")

      print(doc, target = file)
    }
  )

  output$preview_foto <- renderUI({
    req(input$foto_praga)
    b64 <- base64enc::dataURI(file = input$foto_praga$datapath, mime = input$foto_praga$type)
    tags$img(src = b64, style = "width:100%; border-radius:8px; margin-top:8px;")
  })

  output$ficha_praga <- renderUI({
    p_sel <- banco_pragas %>% filter(id == input$sel_praga)
    foto_info <- buscar_foto_especie(p_sel$nome_cientifico)
    card(
      card_header(p_sel$nome),
      if (isTRUE(foto_info$ok)) tags$img(src = foto_info$url, style = "max-height:260px; border-radius:8px; margin-bottom:12px;"),
      div(class = "bloco-tecnico", strong("O que é: "), p_sel$biologia),
      div(class = "bloco-tecnico", strong("Como cuidar: "), p_sel$manejo),
      div(class = "bloco-tecnico", strong("Abelhas e polinizadores: "), p_sel$polinizadores),
      div(class = "bloco-tecnico", strong("Curiosidade: "), p_sel$curiosidade)
    )
  })

  observeEvent(input$btn_ouvir_praga, {
    p_sel <- banco_pragas %>% filter(id == input$sel_praga)
    falar(paste(p_sel$nome, ".", p_sel$biologia, p_sel$manejo))
  })

  # ============================================================================
  # SERVIDOR — ABA ESG & MÓDULO 16m² (PROJETO AMAOSAHF)
  # ============================================================================
  calc_esg <- reactive({
    rec <- input$fin_receita; cv <- input$fin_cv; cf <- input$fin_cf
    inv <- input$fin_inv; cic <- input$fin_ciclos
    custo_total <- cv + cf
    lucro_op    <- rec - custo_total
    pis_cofins  <- max(0, lucro_op * 0.0365)
    lucro_trib  <- lucro_op - pis_cofins
    ir          <- max(0, lucro_trib * 0.03)
    lucro_liq   <- lucro_trib - ir
    mc          <- rec - cv
    pe          <- ifelse(mc > 0, (cf / mc) * 100, NA)
    lucrat      <- ifelse(rec > 0, (lucro_liq / rec) * 100, 0)
    rentab      <- ifelse(inv > 0, (lucro_liq / inv) * 100, 0)
    pri         <- ifelse(lucro_liq > 0, inv / (lucro_liq * cic), NA)
    list(mc = mc, ll = lucro_liq, pe = pe, lucrat = lucrat, rentab = rentab, pri = pri)
  })

  output$kpi_mc     <- renderText({ sprintf("R$ %.2f", calc_esg()$mc) })
  output$kpi_ll     <- renderText({ sprintf("R$ %.2f", calc_esg()$ll) })
  output$kpi_pe     <- renderText({ ifelse(is.na(calc_esg()$pe), "—", sprintf("%.2f%%", calc_esg()$pe)) })
  output$kpi_lucrat <- renderText({ sprintf("%.2f%%", calc_esg()$lucrat) })
  output$kpi_rentab <- renderText({ sprintf("%.2f%%", calc_esg()$rentab) })
  output$kpi_pri    <- renderText({ ifelse(is.na(calc_esg()$pri), "—", sprintf("%.1f anos", calc_esg()$pri)) })

  output$box_agua_esg <- renderUI({
    chuva_mm <- rv_clima()$chuva_mm
    vol <- input$agua_area * chuva_mm
    pct <- min(100, (vol / input$agua_cisterna) * 100)
    div(class = "bloco-tecnico", style = "border-left-color:#00d9f5;",
        sprintf("Previsão de 5 dias (Open-Meteo): %.1f mm de chuva em %.0f m² = %.0f L captáveis (%.1f%% da cisterna vertical de %.0f L).",
                chuva_mm, input$agua_area, vol, pct, input$agua_cisterna))
  })

  matriz_esg_df <- data.frame(
    Nivel = c("Objetivo Geral", "Objetivo do Projeto", "Resultados", "Atividades"),
    Indicador = c(
      "Impacto (14 ODS da ONU)",
      "Efetividade (Renda, Segurança Alimentar e Hídrica)",
      "Eficácia (30 mulheres qualificadas / 30 propostas técnicas)",
      "Eficiência (Módulo 16m² / R$ 100 HT / material digital)"
    ),
    Verificacao = c(
      "Relatórios anuais de impacto ESG",
      "Receita mensal recorrente e cooperativa",
      "Certificados e atas da Diretoria ESG",
      "Cronograma físico-financeiro"
    ),
    stringsAsFactors = FALSE
  )

  output$tabela_matriz_esg <- renderTable({ matriz_esg_df })

  output$baixar_csv_esg <- downloadHandler(
    filename = function() { paste0("matriz_logica_esg_", Sys.Date(), ".csv") },
    content = function(file) { write.csv2(matriz_esg_df, file, row.names = FALSE, fileEncoding = "UTF-8") }
  )

  observeEvent(input$btn_ouvir_esg, {
    f <- calc_esg()
    falar(sprintf(
      "Resumo do módulo de 16 metros quadrados: margem de contribuição de %.0f reais, lucro líquido de %.0f reais por ciclo, lucratividade de %.1f por cento e retorno do investimento estimado em %.1f anos.",
      f$mc, f$ll, f$lucrat, ifelse(is.na(f$pri), 0, f$pri)
    ))
  })
}

shinyApp(ui, server)
