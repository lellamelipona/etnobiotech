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
        # Título principal
        body_add_par("RELATÓRIO TÉCNICO — ETNOBIOTECH", style = "heading 1") %>%
        body_add_par("Assistência Técnica e Extensão Rural (ATER) | Apoio ao PNAE", style = "heading 2") %>%
        body_add_par(sprintf(
          "Emissão: %s  |  Referência: SAFe-UFPE (Recife / Jaboatão dos Guararapes – PE)",
          format(Sys.Date(), "%d/%m/%Y")
        )) %>%
        body_add_par("") %>%

        # 1. Resumo Executivo e Clima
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

        # 2. Tabela Técnica Limpa
        body_add_par("2. Diagnóstico por Cadeia Produtiva", style = "heading 2") %>%
        body_add_table(value = df_rel, style = "table_template") %>%
        body_add_par("") %>%

        # 3. Bloco ESG e Captação Hídrica
        body_add_par("3. Sustentabilidade Hídrica — Módulo 16 m² ESG", style = "heading 2") %>%
        body_add_par(sprintf(
          "Com a previsão de %.1f mm de chuva em área de captação de %.0f m², estima-se potencial de %.0f L captáveis na cisterna vertical de %.0f L.",
          c$chuva_mm, input$agua_area, vol_agua, input$agua_cisterna
        )) %>%
        body_add_par("") %>%

        # 4. Encaminhamentos e Assinatura
        body_add_par("4. Validação e Assinaturas", style = "heading 2") %>%
        body_add_par("Observações de campo: ___________________________________________________________") %>%
        body_add_par("_______________________________________________________________________________") %>%
        body_add_par("") %>%
        body_add_par("____________________________________          ____________________________________") %>%
        body_add_par("Responsável Técnico (ATER)                          Produtor(a) / Representante Familiar")

      print(doc, target = file)
    }
  )
