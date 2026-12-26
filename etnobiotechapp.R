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

# Novo nome para garantir que o R carregue os novos pontos e cadeias produtivas
ARQUIVO_HIST <- "historico_etnobiotech_v66.csv"

# Traduz o código interno do tipo para rótulo amigável nos relatórios ATER/PNAE
rotulo_tipo <- function(tipo) {
  case_when(
    tipo == "rocado"  ~ "Horta / SAF",
    tipo == "colmeia" ~ "Meliponicultura (Mel)",
    tipo == "agua"    ~ "Aquaponia / Água",
    tipo == "aves"    ~ "Aves / Quintal Produtivo",
    TRUE              ~ tipo
  )
}

# Guia simples e direto (com nome científico apenas para buscar a foto real)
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

# Busca foto real da espécie na internet (iNaturalist, grátis e sem senha)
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

# Busca Chuva, Força do Sol, Vento, UV e Temperatura via Open-Meteo (SAFe-UFPE)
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

# Dicas em linguagem popular (roça + saúde de quem trabalha no sol)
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

# Explica o pH / Acidez da água e da terra de forma simples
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
    if (!"declividade_pct" %in% names(df)) {
      df$declividade_pct <- ifelse(df$tipo == "rocado", 14, 0)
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
      data = as.Date(c(Sys.Date() - 14, Sys.Date() - 7, Sys.Date(), Sys.Date(), Sys.Date(), Sys.Date())),
      stringsAsFactors = FALSE
    )
    write.csv2(df_init, ARQUIVO_HIST, row.names = FALSE, fileEncoding = "UTF-8")
    return(df_init)
  }
}

# Regras agronômicas e etnobiológicas (Terra + Mel + Água/pH + Aves + Chuva + Ladeira)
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
        tipo == "agua" & (ph < 5.5 | ph > 8.5)                                      ~ "orange",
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
        tipo == "agua" & status_cor == "orange" ~
          sprintf("Atenção com a água em %s. O pH está em %.1f. %s", nome, ph, gerar_dica_ph(ph, "agua")),
        tipo == "agua" ~
          sprintf("A água em %s está boa, com pH em %.1f. %s", nome, ph, gerar_dica_ph(ph, "agua")),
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
# 2. VISUAL — BUSINESS FUTURISTA (ESCURO, LIMPO) COM PALAVRAS SIMPLES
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
  title = tags$span(
    style = "font-family: 'Space Grotesk', sans-serif; font-weight: 700; letter-spacing: 1.5px; color: #00f5a0;",
    "ETNOBIOTECH ", tags$span(style = "color: #8b949e; font-size: 12px; font-weight: 400;", "v6.6 | BNDES Garagem")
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

      $(document).on('shiny:connected', function() {
        carregarVozes();
      });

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
        msg.lang = 'pt-BR';
        msg.rate = rate;
        msg.pitch = pitch;

        if (nomeVoz) {
          var escolhida = vozesDisponiveis.find(function(v) { return v.name === nomeVoz; });
          if (escolhida) {
            msg.voice = escolhida;
            msg.lang = escolhida.lang;
          }
        }
        window.speechSynthesis.speak(msg);
      }

      function pararTexto() {
        if ('speechSynthesis' in window) {
          window.speechSynthesis.cancel();
        }
      }

      Shiny.addCustomMessageHandler('tocar_audio', function(payload) {
        falarTexto(payload);
      });
      Shiny.addCustomMessageHandler('parar_audio', function(x) {
        pararTexto();
      });
    ")),
    tags$style(HTML("
      body {
        background: radial-gradient(circle at top right, #0e1e26 0%, #070b0f 45%, #05080b 100%) fixed !important;
        color: #e6edf3;
      }
      .navbar {
        border-bottom: 1px solid rgba(0, 245, 160, 0.25) !important;
        backdrop-filter: blur(12px);
      }
      .navbar-toggler {
        border: 1px solid rgba(0, 245, 160, 0.6) !important;
        padding: 6px 10px;
      }
      .navbar-toggler:focus {
        box-shadow: 0 0 10px rgba(0, 245, 160, 0.45) !important;
      }
      .navbar-toggler-icon {
        background-image: url(\"data:image/svg+xml,%3csvg xmlns='http://www.w3.org/2000/svg' viewBox='0 0 30 30'%3e%3cpath stroke='%2300f5a0' stroke-linecap='round' stroke-miterlimit='10' stroke-width='2.5' d='M4 7h22M4 15h22M4 23h22'/%3e%3c/svg%3e\") !important;
      }
      .nav-link {
        text-transform: uppercase;
        font-size: 12px;
        letter-spacing: 1px;
        font-weight: 600;
        color: #8b949e !important;
      }
      .nav-link.active {
        color: #00f5a0 !important;
        border-bottom: 2px solid #00f5a0;
      }
      .card {
        background: rgba(13, 20, 28, 0.72) !important;
        border: 1px solid rgba(255, 255, 255, 0.08) !important;
        border-radius: 12px !important;
        backdrop-filter: blur(14px);
        box-shadow: 0 8px 32px rgba(0, 0, 0, 0.35);
      }
      .card-header {
        background: rgba(255, 255, 255, 0.02) !important;
        border-bottom: 1px solid rgba(255, 255, 255, 0.08) !important;
        font-size: 12px;
        letter-spacing: 1.1px;
        text-transform: uppercase;
        color: #00d9f5;
      }
      .btn-tech {
        width: 100%;
        padding: 13px 16px;
        font-size: 13px;
        font-weight: 600;
        letter-spacing: 0.8px;
        text-transform: uppercase;
        border-radius: 8px;
        margin-bottom: 10px;
        border: 1px solid rgba(0, 245, 160, 0.35);
        background: rgba(0, 245, 160, 0.08);
        color: #00f5a0;
        transition: all 0.2s ease;
      }
      .btn-tech:hover {
        background: #00f5a0;
        color: #070b0f;
        box-shadow: 0 0 18px rgba(0, 245, 160, 0.45);
      }
      .btn-tech-cyan {
        border-color: rgba(0, 217, 245, 0.35);
        background: rgba(0, 217, 245, 0.08);
        color: #00d9f5;
      }
      .btn-tech-cyan:hover {
        background: #00d9f5;
        color: #070b0f;
        box-shadow: 0 0 18px rgba(0, 217, 245, 0.45);
      }
      .btn-tech-danger {
        border-color: rgba(255, 77, 109, 0.35);
        background: rgba(255, 77, 109, 0.08);
        color: #ff4d6d;
      }
      .btn-tech-danger:hover {
        background: #ff4d6d;
        color: #070b0f;
      }
      .btn-tech-outline {
        border-color: rgba(255, 255, 255, 0.18);
        background: rgba(255, 255, 255, 0.03);
        color: #e6edf3;
      }
      .btn-tech-outline:hover {
        background: rgba(255, 255, 255, 0.12);
        color: #ffffff;
      }
      .status-panel {
        border-radius: 12px;
        padding: 18px 20px;
        margin-bottom: 12px;
        background: rgba(13, 20, 28, 0.85);
        border: 1px solid rgba(255,255,255,0.1);
      }
      .status-pill {
        display: inline-block;
        padding: 4px 10px;
        border-radius: 20px;
        font-size: 11px;
        font-weight: 700;
        letter-spacing: 0.8px;
        text-transform: uppercase;
        margin-bottom: 8px;
      }
      .kpi-card {
        background: rgba(13, 20, 28, 0.72);
        border: 1px solid rgba(255, 255, 255, 0.08);
        border-top: 2px solid #00f5a0;
        border-radius: 10px;
        padding: 16px;
        margin-bottom: 12px;
      }
      .kpi-label {
        font-size: 11px;
        letter-spacing: 1px;
        text-transform: uppercase;
        color: #8b949e;
        margin-bottom: 6px;
      }
      .kpi-value {
        font-family: 'Space Grotesk', sans-serif;
        font-size: 26px;
        font-weight: 700;
        color: #e6edf3;
        margin: 0;
      }
      .kpi-sub {
        background: rgba(13, 20, 28, 0.55);
        border: 1px solid rgba(255, 255, 255, 0.07);
        border-left: 3px solid #00d9f5;
        border-radius: 8px;
        padding: 12px 14px;
        margin-bottom: 12px;
      }
      .badge-live {
        display: inline-flex;
        align-items: center;
        gap: 8px;
        background: rgba(0, 245, 160, 0.08);
        border: 1px solid rgba(0, 245, 160, 0.3);
        color: #00f5a0;
        padding: 5px 12px;
        border-radius: 20px;
        font-size: 11px;
        letter-spacing: 0.8px;
        text-transform: uppercase;
        margin-bottom: 12px;
      }
      .bloco-tecnico {
        border-radius: 8px;
        padding: 14px 16px;
        margin-bottom: 10px;
        background: rgba(255, 255, 255, 0.025);
        border-left: 3px solid #00f5a0;
        font-size: 14px;
        line-height: 1.55;
      }
      .legenda-mapa {
        display: flex;
        gap: 16px;
        flex-wrap: wrap;
        font-size: 12px;
        color: #c9d1d9;
        margin-top: 8px;
      }
      .table {
        color: #e6edf3 !important;
        font-size: 13px;
      }
      .table thead th {
        color: #00d9f5;
        text-transform: uppercase;
        font-size: 11px;
        letter-spacing: 0.8px;
        border-bottom: 1px solid rgba(255,255,255,0.12) !important;
      }
      .table td {
        border-bottom: 1px solid rgba(255,255,255,0.06) !important;
      }
    "))
  ),
  
  # ABA 1: MINHA ROÇA (ÁUDIO E MAPA)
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
  
  # ABA 2: ANOTAR MEDIÇÃO (KIT MÓVEL)
  nav_panel(
    title = "Anotar Medição",
    layout_sidebar(
      sidebar = sidebar(
        title = "Nova Anotação",
        bg = "#0b1117",
        textInput("in_nome", "Nome do lugar:", value = "Horta Anual"),
        selectInput("in_tipo", "Cadeia produtiva / Área:", choices = c(
          "Horta / SAF" = "rocado",
          "Caixas de Abelha (Mel)" = "colmeia",
          "Aquaponia / Recursos Hídricos" = "agua",
          "Aves / Quintal Produtivo" = "aves"
        )),
        conditionalPanel(
          condition = "input.in_tipo == 'rocado'",
          sliderInput("in_umidade", "Quão molhada está a terra (%):", min = 5, max = 95, value = 22),
          sliderInput("in_decliv", "Inclinação / Ladeira (%):", min = 0, max = 45, value = 14)
        ),
        conditionalPanel(
          condition = "input.in_tipo == 'colmeia'",
          sliderInput("in_brix", "Água no mel (%):", min = 15, max = 25, value = 19.2, step = 0.2)
        ),
        sliderInput("in_ph", "Acidez / pH:", min = 3.5, max = 9.0, value = 6.5, step = 0.1),
        div(
          style = "background: rgba(0, 217, 245, 0.06); border: 1px solid rgba(0, 217, 245, 0.25); border-radius: 8px; padding: 10px 12px; font-size: 12px; color: #c9d1d9; margin-bottom: 12px;",
          strong(style = "color:#00d9f5;", "Guia rápido do pH:"), br(),
          "• Abaixo de 5.5: Ácida (azeda) — cuidado com canos, plantas e aves", br(),
          "• 5.5 a 7.5: Ideal / Boa — ótima para horta, aquaponia e aves", br(),
          "• Acima de 8.5: Muito alcalina (salobra) — pode queimar raízes"
        ),
        hr(),
        p(style = "font-size: 12px; color: #8b949e;", "Toque no mapa ao lado para marcar o lugar:"),
        numericInput("in_lat", "Latitude:", value = -8.050306, step = 0.0005),
        numericInput("in_lng", "Longitude:", value = -34.949134, step = 0.0005),
        actionButton("btn_salvar_kit", "Salvar Medição", class = "btn-tech", icon = icon("floppy-disk"))
      ),
      card(
        card_header("Toque no mapa para escolher o lugar (SAFe-UFPE)"),
        leafletOutput("mapa_coleta", height = "430px"),
        uiOutput("feedback_kit")
      )
    )
  ),
  
  # ABA 3: PAINEL DO GESTOR / PREFEITURA (B2G)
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
        card(
          card_header("Histórico de Água na Terra"),
          plotOutput("grafico_umidade", height = "300px")
        )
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
  
  # ABA 4: INSETOS E ABELHAS (FOTO + GUIA)
  nav_panel(
    title = "Insetos e Abelhas",
    fluidRow(
      column(
        width = 5,
        card(
          card_header("Foto tirada na roça"),
          fileInput(
            "foto_praga",
            "Escolha ou tire uma foto:",
            accept = c("image/png", "image/jpeg", "image/jpg"),
            buttonLabel = "Abrir câmera / fotos",
            placeholder = "Nenhuma foto ainda"
          ),
          uiOutput("preview_foto"),
          hr(),
          selectInput(
            "sel_praga",
            "Qual bichinho ou problema você quer ver?",
            choices = setNames(banco_pragas$id, banco_pragas$nome)
          ),
          actionButton("btn_ouvir_praga", "Ouvir explicação", class = "btn-tech", icon = icon("volume-high"))
        )
      ),
      column(
        width = 7,
        uiOutput("ficha_praga")
      )
    )
  )
)

# ==============================================================================
# 3. SERVIDOR
# ==============================================================================

server <- function(input, output, session) {
  
  clima_atual <- buscar_clima_completo()
  rv_clima <- reactiveVal(clima_atual)
  chuva_5d <- reactiveVal(clima_atual$chuva_mm)
  status_online <- reactiveVal(clima_atual$online)
  
  rv_historico <- reactiveVal(carregar_historico())
  ponto_ativo <- reactiveVal("rocado")
  rv_cache_fotos <- reactiveVal(list())
  
  # Seletor de voz em português (carregado dinamicamente do aparelho/navegador)
  output$seletor_voz <- renderUI({
    req(input$vozes_pt_lista)
    div(
      style = "margin-bottom: 10px;",
      selectInput(
        "voz_escolhida",
        label = tags$span(style = "font-size: 11px; letter-spacing: 0.8px; text-transform: uppercase; color: #8b949e;", "Voz da locução:"),
        choices = input$vozes_pt_lista,
        width = "100%"
      )
    )
  })
  
  # Função auxiliar centralizada para falar sempre com a voz escolhida pelo usuário
  falar <- function(texto) {
    session$sendCustomMessage("tocar_audio", list(
      texto = texto,
      voz   = input$voz_escolhida,
      rate  = 0.88,
      pitch = 1.0
    ))
  }
  
  dados_avaliados <- reactive({
    gerar_diagnostico(rv_historico(), chuva_5d(), rv_clima()$temp_max)
  })
  
  output$badge_conexao <- renderUI({
    c <- rv_clima()
    dicas <- gerar_texto_clima_lavoura(c)
    if (status_online()) {
      div(
        class = "badge-live",
        icon("circle", class = "fa-2xs"),
        sprintf("AO VIVO (SAFe-UFPE) | CHUVA %.0f MM | VENTO %.0f KM/H | SOL %s (UV %.1f) | %.0f–%.0f °C",
                c$chuva_mm, c$vento_max_kmh, dicas$nivel_uv, c$uv_max, c$temp_min, c$temp_max)
      )
    } else {
      div(
        class = "badge-live",
        style = "border-color: rgba(255,183,3,0.4); color: #ffb703; background: rgba(255,183,3,0.08);",
        icon("circle", class = "fa-2xs"),
        "SEM INTERNET | USANDO DADOS SALVOS NO APARELHO"
      )
    }
  })
  
  # Cuidados com o sol (Aba 1)
  output$painel_uv_executivo <- renderUI({
    c <- rv_clima()
    cor_uv <- if (c$uv_max >= 8) "#ff4d6d" else if (c$uv_max >= 6) "#ffb703" else "#00f5a0"
    nivel <- gerar_texto_clima_lavoura(c)$nivel_uv
    
    div(
      class = "status-panel",
      style = sprintf("padding: 14px 16px; border-left: 3px solid %s;", cor_uv),
      div(
        style = "display: flex; justify-content: space-between; align-items: center; margin-bottom: 10px;",
        tags$span(style = "font-size: 11px; letter-spacing: 1px; text-transform: uppercase; color: #8b949e;", "Cuidados com a Saúde no Sol"),
        tags$span(style = sprintf("font-size: 11px; font-weight: 700; color: %s;", cor_uv), sprintf("SOL %s (%.1f)", nivel, c$uv_max))
      ),
      fluidRow(
        column(3, div(style = "text-align: center; font-size: 11px; color: #e6edf3;", icon("droplet", style = "color:#00d9f5; margin-bottom:4px;"), br(), "BEBER ÁGUA")),
        column(3, div(style = "text-align: center; font-size: 11px; color: #e6edf3;", icon("hat-cowboy", style = "color:#00f5a0; margin-bottom:4px;"), br(), "CHAPÉU")),
        column(3, div(style = "text-align: center; font-size: 11px; color: #e6edf3;", icon("shield-halved", style = "color:#ffb703; margin-bottom:4px;"), br(), "PROTETOR")),
        column(3, div(style = "text-align: center; font-size: 11px; color: #e6edf3;", icon("clock", style = "color:#ff4d6d; margin-bottom:4px;"), br(), "SOMBRA 10–16H"))
      )
    )
  })
  
  # Ícones por cadeia produtiva
  criar_icones <- function(df) {
    awesomeIcons(
      icon = ifelse(df$tipo == "rocado", "seedling",
                    ifelse(df$tipo == "colmeia", "bug",
                           ifelse(df$tipo == "aves", "feather", "droplet"))),
      library = "fa",
      markerColor = df$status_cor,
      iconColor = "white"
    )
  }
  
  # Mapa Produtor
  output$mapa_propriedade <- renderLeaflet({
    df <- dados_avaliados()
    leaflet(df) %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Foto de Satélite") %>%
      addProviderTiles(providers$CartoDB.DarkMatter, group = "Mapa Escuro") %>%
      addProviderTiles(providers$Esri.WorldTopoMap, group = "Relevo / Ladeiras") %>%
      setView(lng = mean(df$lng, na.rm = TRUE), lat = mean(df$lat, na.rm = TRUE), zoom = 18) %>%
      addAwesomeMarkers(
        lng = ~lng, lat = ~lat,
        layerId = ~id,
        icon = criar_icones(df),
        label = ~nome,
        labelOptions = labelOptions(textsize = "13px", direction = "top"),
        group = "Pontos da Roça"
      ) %>%
      addCircles(
        lng = ~lng, lat = ~lat,
        radius = ~ifelse(status_cor == "red", 18, ifelse(status_cor == "orange", 14, 12)),
        color = ~ifelse(status_cor == "red", "#ff4d6d", ifelse(status_cor == "orange", "#ffb703", "#00f5a0")),
        fillOpacity = 0.22,
        stroke = TRUE,
        weight = 1.5,
        group = "Área de Atenção"
      ) %>%
      addCircles(
        lng = mean(df$lng, na.rm = TRUE),
        lat = mean(df$lat, na.rm = TRUE),
        radius = 120,
        color = "#00d9f5",
        fillOpacity = 0.06,
        dashArray = "4, 6",
        weight = 1.5,
        group = "Chuva na Região"
      ) %>%
      addLayersControl(
        baseGroups = c("Foto de Satélite", "Mapa Escuro", "Relevo / Ladeiras"),
        overlayGroups = c("Pontos da Roça", "Área de Atenção", "Chuva na Região"),
        options = layersControlOptions(collapsed = FALSE)
      )
  })
  
  # Mapa Coleta (SAFe-UFPE)
  output$mapa_coleta <- renderLeaflet({
    df <- dados_avaliados()
    leaflet(df) %>%
      addProviderTiles(providers$CartoDB.DarkMatter, group = "Mapa Escuro") %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Foto de Satélite") %>%
      setView(lng = -34.949134, lat = -8.050306, zoom = 18) %>%
      addCircleMarkers(lng = ~lng, lat = ~lat, radius = 6, color = "#00f5a0",
                       fillOpacity = 0.9, label = ~nome) %>%
      addLayersControl(
        baseGroups = c("Mapa Escuro", "Foto de Satélite"),
        options = layersControlOptions(collapsed = FALSE)
      )
  })
  
  # Mapa do Gestor (Aba 3)
  output$mapa_gestor <- renderLeaflet({
    df <- dados_avaliados()
    leaflet(df) %>%
      addProviderTiles(providers$CartoDB.DarkMatter, group = "Mapa Escuro") %>%
      addProviderTiles(providers$Esri.WorldImagery, group = "Foto de Satélite") %>%
      setView(lng = mean(df$lng, na.rm = TRUE), lat = mean(df$lat, na.rm = TRUE), zoom = 18) %>%
      addAwesomeMarkers(
        lng = ~lng, lat = ~lat,
        icon = criar_icones(df),
        label = ~paste0(nome, " — ", status_label),
        labelOptions = labelOptions(textsize = "12px", direction = "top")
      ) %>%
      addCircles(
        lng = ~lng, lat = ~lat,
        radius = ~ifelse(status_cor == "red", 18, ifelse(status_cor == "orange", 14, 12)),
        color = ~ifelse(status_cor == "red", "#ff4d6d", ifelse(status_cor == "orange", "#ffb703", "#00f5a0")),
        fillOpacity = 0.22,
        weight = 1.5
      ) %>%
      addLayersControl(
        baseGroups = c("Mapa Escuro", "Foto de Satélite"),
        options = layersControlOptions(collapsed = FALSE)
      )
  })
  
  observeEvent(input$mapa_coleta_click, {
    click <- input$mapa_coleta_click
    updateNumericInput(session, "in_lat", value = round(click$lat, 5))
    updateNumericInput(session, "in_lng", value = round(click$lng, 5))
  })
  
  observeEvent(input$mapa_propriedade_marker_click, {
    ponto_ativo(input$mapa_propriedade_marker_click$id)
    item <- dados_avaliados() %>% filter(id == input$mapa_propriedade_marker_click$id)
    if (nrow(item) > 0) falar(item$mensagem_voz[1])
  })
  
  # Cartão da área selecionada
  output$cartao_selecionado <- renderUI({
    item <- dados_avaliados() %>% filter(id == ponto_ativo())
    if (nrow(item) == 0) item <- dados_avaliados()[1, ]
    
    cor_borda <- switch(item$status_cor[1], "red" = "#ff4d6d", "orange" = "#ffb703", "green" = "#00f5a0")
    bg_pill   <- switch(item$status_cor[1], "red" = "rgba(255,77,109,0.18)", "orange" = "rgba(255,183,3,0.18)", "green" = "rgba(0,245,160,0.18)")
    
    div(
      class = "status-panel",
      style = sprintf("border-left: 4px solid %s;", cor_borda),
      tags$span(class = "status-pill", style = sprintf("background:%s; color:%s;", bg_pill, cor_borda), item$status_label[1]),
      h3(item$nome[1], style = "margin-top: 4px; margin-bottom: 8px; font-weight: 700; color: #ffffff;"),
      p(item$mensagem_voz[1], style = "font-size: 14px; color: #c9d1d9; margin-bottom: 0; line-height: 1.55;")
    )
  })
  
  output$btn_whatsapp <- renderUI({
    item <- dados_avaliados() %>% filter(id == ponto_ativo())
    if (nrow(item) == 0) item <- dados_avaliados()[1, ]
    c <- rv_clima()
    dicas <- gerar_texto_clima_lavoura(c)
    texto_wpp <- URLencode(paste0(
      "*ETNOBIOTECH | Aviso da Roça (SAFe-UFPE) — ", item$nome[1], "*\n",
      item$mensagem_voz[1], "\n",
      sprintf("Chuva (5 dias): %.0f mm | Vento: %.0f km/h | Sol: %s (UV %.1f)\n",
              c$chuva_mm, c$vento_max_kmh, dicas$nivel_uv, c$uv_max),
      "Cuidado com o sol: ", dicas$saude
    ))
    tags$a(
      href = paste0("https://wa.me/?text=", texto_wpp),
      target = "_blank",
      class = "btn btn-tech",
      icon("whatsapp"), " Mandar no WhatsApp"
    )
  })
  
  observeEvent(input$btn_ouvir, {
    item <- dados_avaliados() %>% filter(id == ponto_ativo())
    if (nrow(item) > 0) falar(item$mensagem_voz[1])
  })
  
  observeEvent(input$btn_parar, {
    session$sendCustomMessage("parar_audio", TRUE)
  })
  
  observeEvent(input$btn_chuva, {
    dicas <- gerar_texto_clima_lavoura(rv_clima())
    falar(dicas$fala)
  })
  
  observeEvent(input$btn_gravar, {
    msg <- "Este recurso de coleta por voz estará disponível na próxima etapa do aplicativo."
    falar(msg)
    output$aviso_voz <- renderUI({
      div(style = "padding: 10px; border: 1px solid rgba(0,217,245,0.3); border-radius: 8px; text-align: center; font-size: 12px; color: #00d9f5;",
          "Coleta por voz prevista no roadmap de evolução (mobile).")
    })
  })
  
  observeEvent(input$btn_salvar_kit, {
    nome_limpo <- iconv(input$in_nome, from = "UTF-8", to = "ASCII//TRANSLIT")
    id_gerado <- tolower(trimws(nome_limpo))
    
    df_atual <- rv_historico()
    existente <- df_atual %>% filter(tolower(nome) == tolower(trimws(input$in_nome)))
    if (nrow(existente) > 0) {
      id_gerado <- existente$id[1]
    } else {
      id_gerado <- gsub("[^a-z0-9]", "_", id_gerado)
    }
    
    nova_linha <- data.frame(
      id = id_gerado,
      nome = trimws(input$in_nome),
      tipo = input$in_tipo,
      lat = input$in_lat,
      lng = input$in_lng,
      umidade_solo = ifelse(input$in_tipo == "rocado", input$in_umidade, NA),
      ph = input$in_ph,
      brix_umidade_mel = ifelse(input$in_tipo == "colmeia", input$in_brix, NA),
      declividade_pct = ifelse(input$in_tipo == "rocado", input$in_decliv, 0),
      data = Sys.Date(),
      stringsAsFactors = FALSE
    )
    
    df_novo <- bind_rows(df_atual, nova_linha)
    write.csv2(df_novo, ARQUIVO_HIST, row.names = FALSE, fileEncoding = "UTF-8")
    rv_historico(df_novo)
    ponto_ativo(id_gerado)
    
    item_novo <- gerar_diagnostico(df_novo, chuva_5d(), rv_clima()$temp_max) %>% filter(id == id_gerado)
    if (nrow(item_novo) > 0) {
      falar(item_novo$mensagem_voz[1])
    }
    
    output$feedback_kit <- renderUI({
      div(style = "margin-top: 12px; padding: 12px; border-radius: 8px; background: rgba(0,245,160,0.1); border: 1px solid rgba(0,245,160,0.35); color: #00f5a0; font-size: 13px;",
          strong("Anotação salva! — "),
          item_novo$mensagem_voz[1])
    })
  })
  
  # KPIs Principais
  output$kpi_total <- renderText({ nrow(dados_avaliados()) })
  output$kpi_criticos <- renderText({ sum(dados_avaliados()$status_cor == "red") })
  output$kpi_atencao <- renderText({ sum(dados_avaliados()$status_cor == "orange") })
  output$kpi_chuva <- renderText({ sprintf("%.0f mm", chuva_5d()) })
  
  # KPIs Secundários
  output$kpi_luz <- renderText({ sprintf("%.1f MJ/m²", rv_clima()$radiacao_mj) })
  output$kpi_vento <- renderText({ sprintf("%.1f km/h", rv_clima()$vento_max_kmh) })
  output$kpi_temp <- renderText({ sprintf("%.0f° / %.0f°C", rv_clima()$temp_min, rv_clima()$temp_max) })
  output$kpi_et0 <- renderText({ sprintf("%.1f mm/dia", rv_clima()$et0_mm) })
  output$kpi_uv <- renderText({
    c <- rv_clima()
    sprintf("%.1f (%s)", c$uv_max, gerar_texto_clima_lavoura(c)$nivel_uv)
  })
  
  output$card_dicas_lavoura <- renderUI({
    dicas <- gerar_texto_clima_lavoura(rv_clima())
    card(
      style = "margin-bottom: 12px;",
      card_header("Dicas para a Roça e Saúde de Quem Trabalha (5 dias)"),
      p(strong(style = "color:#00d9f5;", "Vento e calda: "), dicas$vento, style = "font-size: 13px; margin-bottom: 6px;"),
      p(strong(style = "color:#00f5a0;", "Força do sol: "), dicas$luz, style = "font-size: 13px; margin-bottom: 6px;"),
      p(strong(style = "color:#ffb703;", "Cuidados com a saúde e água: "), dicas$saude, style = "font-size: 13px; margin-bottom: 0;")
    )
  })
  
  # Gráfico Dark Futurista
  output$grafico_umidade <- renderPlot({
    df_solo <- rv_historico() %>% filter(!is.na(umidade_solo))
    validate(need(nrow(df_solo) > 0, "Ainda não há medições da terra."))
    
    ggplot(df_solo, aes(x = data, y = umidade_solo, color = nome, group = nome)) +
      geom_line(linewidth = 1.2) +
      geom_point(size = 3) +
      geom_hline(yintercept = 30, linetype = "dashed", color = "#ff4d6d", linewidth = 0.8) +
      scale_color_manual(values = c("#00f5a0", "#00d9f5", "#ffb703", "#ff4d6d")) +
      labs(x = "Dia da medição", y = "Água na terra (%)", color = "Lugar") +
      theme_minimal(base_size = 12) +
      theme(
        plot.background = element_rect(fill = "#0d141c", color = NA),
        panel.background = element_rect(fill = "#0d141c", color = NA),
        panel.grid.major = element_line(color = "#1f2933"),
        panel.grid.minor = element_blank(),
        axis.text = element_text(color = "#8b949e"),
        axis.title = element_text(color = "#e6edf3"),
        legend.background = element_rect(fill = "#0d141c", color = NA),
        legend.text = element_text(color = "#e6edf3"),
        legend.title = element_text(color = "#00d9f5"),
        legend.position = "bottom"
      )
  }, bg = "#0d141c")
  
  output$tabela_gestor <- renderTable({
    dados_avaliados() %>%
      mutate(Cadeia = rotulo_tipo(tipo)) %>%
      select(
        Lugar = nome,
        Cadeia,
        Situação = status_label,
        `Água na terra (%)` = umidade_solo,
        `Ladeira (%)` = declividade_pct,
        `pH` = ph,
        `Água no mel (%)` = brix_umidade_mel
      )
  })
  
  output$baixar_csv <- downloadHandler(
    filename = function() paste0("relatorio-etnobiotech-", Sys.Date(), ".csv"),
    content = function(file) {
      df_export <- rv_historico() %>%
        mutate(cadeia_produtiva = rotulo_tipo(tipo))
      write.csv2(df_export, file, row.names = FALSE, fileEncoding = "UTF-8")
    }
  )
  
  # Relatório Word (.docx)
  output$baixar_docx <- downloadHandler(
    filename = function() {
      paste0("relatorio-diagnostico-etnobiotech-", Sys.Date(), ".docx")
    },
    content = function(file) {
      df_diag <- dados_avaliados()
      df_hist <- rv_historico()
      c <- rv_clima()
      dicas <- gerar_texto_clima_lavoura(c)
      
      n_total <- nrow(df_diag)
      n_crit <- sum(df_diag$status_cor == "red")
      n_aten <- sum(df_diag$status_cor == "orange")
      n_ok   <- sum(df_diag$status_cor == "green")
      
      doc <- read_docx()
      
      doc <- doc %>%
        body_add_par("EtnobioTech — Relatório da Propriedade e Território (SAFe-UFPE)", style = "heading 1") %>%
        body_add_par(sprintf("Data: %s | Prestação de Contas ATER / PNAE | BNDES Garagem", format(Sys.Date(), "%d/%m/%Y")), style = "Normal") %>%
        body_add_par("", style = "Normal")
      
      sintese <- sprintf(
        "Este relatório reúne as informações da plataforma EtnobioTech, com %d lugar(es) acompanhado(s) e %d anotação(ões) salvas. Situação atual: %d lugar(es) precisando de cuidado agora, %d para ficar de olho e %d tudo certo.",
        n_total, nrow(df_hist), n_crit, n_aten, n_ok
      )
      
      clima_txt <- sprintf(
        "Previsão para 5 dias: %.1f mm de chuva, vento máximo de %.1f km/h, força do sol (radiação) em %.1f MJ/m²/dia, risco de sol (UV) em %.1f (%s), calor entre %.1f °C e %.1f °C e água que seca da terra (ET0) em %.1f mm/dia. %s %s",
        c$chuva_mm, c$vento_max_kmh, c$radiacao_mj, c$uv_max, dicas$nivel_uv,
        c$temp_min, c$temp_max, c$et0_mm, dicas$vento, dicas$luz
      )
      
      doc <- doc %>%
        body_add_par("1. Resumo Geral", style = "heading 2") %>%
        body_add_par(sintese, style = "Normal") %>%
        body_add_par("", style = "Normal") %>%
        body_add_par("2. Tempo e Dicas para a Roça", style = "heading 2") %>%
        body_add_par(clima_txt, style = "Normal") %>%
        body_add_par("", style = "Normal") %>%
        body_add_par("3. Cuidados com a Saúde no Sol", style = "heading 2") %>%
        body_add_par(dicas$saude, style = "Normal") %>%
        body_add_par("", style = "Normal") %>%
        body_add_par("4. Tabela dos Lugares Acompanhados", style = "heading 2") %>%
        body_add_table(
          value = df_diag %>%
            mutate(Cadeia = rotulo_tipo(tipo)) %>%
            select(
              Lugar = nome,
              Cadeia,
              Situação = status_label,
              `Água na terra (%)` = umidade_solo,
              `Ladeira (%)` = declividade_pct,
              `pH` = ph,
              `Água no mel (%)` = brix_umidade_mel
            ),
          style = "table_template"
        ) %>%
        body_add_par("", style = "Normal") %>%
        body_add_par("5. Orientações por Lugar", style = "heading 2")
      
      for (i in seq_len(nrow(df_diag))) {
        item <- df_diag[i, ]
        doc <- doc %>%
          body_add_par(sprintf("%s (%s — %s)", item$nome, rotulo_tipo(item$tipo), item$status_label), style = "heading 3") %>%
          body_add_par(item$mensagem_voz, style = "Normal")
      }
      
      print(doc, target = file)
    }
  )
  
  # Aba 4: Preview da foto tirada na roça
  output$preview_foto <- renderUI({
    req(input$foto_praga)
    b64 <- base64enc::dataURI(file = input$foto_praga$datapath, mime = input$foto_praga$type)
    tags$div(
      style = "text-align: center; margin-top: 10px;",
      tags$img(src = b64, style = "max-width: 100%; max-height: 240px; border-radius: 8px; border: 1px solid rgba(0,245,160,0.4);")
    )
  })
  
  # Aba 4: Ficha simples + foto real da internet com cache
  output$ficha_praga <- renderUI({
    item <- banco_pragas %>% filter(id == input$sel_praga)
    if (nrow(item) == 0) return(NULL)
    
    chave <- item$nome_cientifico[1]
    cache <- rv_cache_fotos()
    if (!chave %in% names(cache)) {
      cache[[chave]] <- buscar_foto_especie(chave)
      rv_cache_fotos(cache)
    }
    foto_ref <- cache[[chave]]
    
    bloco_foto_ref <- if (foto_ref$ok) {
      tags$div(
        style = "text-align: center; margin-bottom: 14px; padding: 10px; background: rgba(0,0,0,0.28); border-radius: 8px; border: 1px solid rgba(0, 217, 245, 0.25);",
        tags$img(
          src = foto_ref$url,
          style = "max-height: 220px; max-width: 100%; border-radius: 6px; border: 1px solid rgba(0, 217, 245, 0.45);"
        ),
        tags$div(
          style = "font-size: 11px; color: #8b949e; margin-top: 6px;",
          paste0("Foto real para comparar (iNaturalist): ", foto_ref$credito)
        )
      )
    } else {
      tags$div(
        style = "font-size: 12px; color: #8b949e; margin-bottom: 12px; padding: 8px 12px; border-radius: 6px; background: rgba(255,255,255,0.03); font-style: italic;",
        "Sem internet para carregar a foto de comparação agora."
      )
    }
    
    card(
      card_header(strong(item$nome[1])),
      bloco_foto_ref,
      div(class = "bloco-tecnico", style = "border-left-color: #00d9f5;",
          tags$span(style = "color:#00d9f5; font-size:11px; letter-spacing:1px; text-transform:uppercase; font-weight:700;", "O que é"),
          br(), item$biologia[1]),
      div(class = "bloco-tecnico", style = "border-left-color: #00f5a0;",
          tags$span(style = "color:#00f5a0; font-size:11px; letter-spacing:1px; text-transform:uppercase; font-weight:700;", "Como cuidar sem veneno"),
          br(), item$manejo[1]),
      div(class = "bloco-tecnico", style = "border-left-color: #ffb703;",
          tags$span(style = "color:#ffb703; font-size:11px; letter-spacing:1px; text-transform:uppercase; font-weight:700;", "Cuidado com as abelhas"),
          br(), item$polinizadores[1]),
      div(class = "bloco-tecnico", style = "border-left-color: #a78bfa; margin-bottom: 0;",
          tags$span(style = "color:#a78bfa; font-size:11px; letter-spacing:1px; text-transform:uppercase; font-weight:700;", "Você sabia?"),
          br(), item$curiosidade[1])
    )
  })
  
  observeEvent(input$btn_ouvir_praga, {
    item <- banco_pragas %>% filter(id == input$sel_praga)
    if (nrow(item) > 0) {
      texto <- paste0(
        item$nome[1], ". ",
        "O que é: ", item$biologia[1], " ",
        "Como cuidar sem veneno: ", item$manejo[1], " ",
        "Cuidado com as abelhas: ", item$polinizadores[1], " ",
        "Você sabia? ", item$curiosidade[1]
      )
      falar(texto)
    }
  })
}

shinyApp(ui, server)
