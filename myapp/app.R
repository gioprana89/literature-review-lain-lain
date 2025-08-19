

#library(webr)


#library(plyr)
library(readxl)
#library(openxlsx)
#library(data.table)
library(shiny)
#library(shinyAce)
#source("chooser.R")

#library(lavaan)

#library(mnormt)
#library(curl)
#library(plspm)


########################################
########UI (User Interface)#############
########################################

modul_literature_review_ui <- function(id) {
  
  
  
  ns <- NS(id)
  
  fluidPage(
  
    
    
    
    tabsetPanel(
      
      tabPanel(title = tags$h5( tags$img(src = "icon_select.gif", width = "30px"), 'Pilih Topik'),
               
               
               uiOutput(ns("radio_button_pilih_topik")),
               
               br()
               
               
      ), #Akhir tabpanel pilih topik
      
      
      tabPanel(title = tags$h5( tags$img(src = "icon_literatur.gif", width = "30px"), 'Data Referensi'),
               
               
               uiOutput(ns("buka_pemilihan_informasi_artikel_jurnal_yang_menggunakan_cfa")),
               DT::DTOutput(ns("buka_data_artikel_jurnal_yang_menggunakan_cfa")),
               
               
               
               uiOutput(ns("buka_pemilihan_informasi_artikel_jurnal_aplikasi_cbsem_amos_tanpa_normalitas_scopus")),
               DT::DTOutput(ns("buka_data_artikel_jurnal_aplikasi_cbsem_amos_tanpa_normalitas_scopus")),
               
               uiOutput(ns("buka_pemilihan_informasi_aplikasi_cbsem_dengan_amos_jurnal_nasional")),
               DT::DTOutput(ns("buka_data_aplikasi_cbsem_dengan_amos_jurnal_nasional")),
               
               
               uiOutput(ns("buka_pemilihan_informasi_aplikasi_cbsem_dengan_lisrel_jurnal_nasional")),
               DT::DTOutput(ns("buka_data_aplikasi_cbsem_dengan_lisrel_jurnal_nasional")),
               
               
               uiOutput(ns("buka_pemilihan_informasi_aplikasi_ancova_dengan_spss_jurnal_nasional")),
               DT::DTOutput(ns("buka_data_aplikasi_aplikasi_ancova_dengan_spss_jurnal_nasional")),
               
               
               
               
               
               
               
               
               uiOutput(ns("buka_pemilihan_informasi_aplikasi_regresi_datapanel_eviews_jurnalnasional")),
               DT::DTOutput(ns("buka_data_aplikasi_aplikasi_regresi_datapanel_eviews_jurnalnasional")),
               
               
               
               
               
               
               
               
               uiOutput(ns("buka_pemilihan_informasi_aplikasi_regresi_datapanel_stata_jurnalnasional")),
               DT::DTOutput(ns("buka_data_aplikasi_aplikasi_regresi_datapanel_stata_jurnalnasional")),
               
               
               
               
               
               
               uiOutput(ns("buka_pemilihan_informasi_aplikasi_2sls_stata_jurnalnasional")),
               DT::DTOutput(ns("buka_data_aplikasi_aplikasi_2sls_stata_jurnalnasional")),
               
               
               
               
               
               
               
               
               
               uiOutput(ns("buka_pemilihan_informasi_aplikasi_manova_spss_jurnalnasional")),
               DT::DTOutput(ns("buka_data_aplikasi_aplikasi_manova_spss_jurnalnasional")),
               
               
               
               
               
               
               
               uiOutput(ns("buka_pemilihan_informasi_aplikasi_var_stata_jurnalnasional")),
               DT::DTOutput(ns("buka_data_aplikasi_aplikasi_var_stata_jurnalnasional")),
               
               
               
               
               
               
               
               uiOutput(ns("buka_pemilihan_informasi_aplikasi_vecm_eviews_jurnalnasional")),
               DT::DTOutput(ns("buka_data_aplikasi_aplikasi_vecm_eviews_jurnalnasional")),
               
               
               
               
               br()
               
               
      ) #Akhir tabpanel data referensi
      
      
      
    ), #Akhir tabsetpanel
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
      
    
    
    
    
    br(),
    

    
    
    
    
   # uiOutput(ns("buka_pemilihan_informasi_Kumpulan_Artikel_di_Jurnal_dengan_Metode_Analisis_Data_PLSSEM")),
    
    
    #uiOutput(ns("buka_pemilihan_informasi")),
    
  
    br(),
    
    
    #DT::DTOutput(ns("buka_data")),


               

    
    
    br(),
    
    
    #DT::DTOutput(ns("buka_data")),

    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    
    br()
    
  ) #Akhir Fluidpage
  
  
} #Akhir dari modul_literature_review_ui

#Akhir dari modul_literature_review_ui
#Akhir dari modul_literature_review_ui
#Akhir dari modul_literature_review_ui
#Akhir dari modul_literature_review_ui











































































########################################
################Server##################
########################################



modul_literature_review_server <- function(input, output, session) {
  
  
  
  nama_topik <- function()
  {
    
    
    nama_topik <- c("Artikel Jurnal yang Menggunakan Metode Analisis Data Confirmatory Factor Analysis (CFA) (6 Artikel)",
                    
                    
                    
                    
 "Artikel Jurnal Aplikasi Covariance Based Structural Equation Modeling (CB-SEM) dengan Software AMOS, tanpa Uji Normalitas, yang Terindeks Scopus (10 Artikel)",
 
 
 
 
 "Aplikasi CB-SEM dengan Software AMOS, pada Artikel di Jurnal Nasional (3 Artikel)",
 
 
 "Aplikasi CB-SEM dengan Software LISREL, pada Artikel di Jurnal Nasional (3 Artikel)",
 
 
 
 
 
 
 
 "Aplikasi Analysis of Covariance (ANCOVA) dengan Software SPSS, pada Artikel di Jurnal Nasional (1 Artikel)",
 
 
 
 
 
 
 "Aplikasi Regresi Data Panel dengan Software EViews, pada Artikel di Jurnal Nasional (1 Artikel)",
 
 
 
 "Aplikasi Regresi Data Panel dengan Software STATA, pada Artikel di Jurnal Nasional (1 Artikel)",
 
 
 
 
 
 
 "Aplikasi Two Stage Least Squares (2SLS) dengan Software STATA, pada Artikel di Jurnal Nasional (1 Artikel)",
 
 
 
 
 
 "Aplikasi Multivariate Analysis of Variance (MANOVA) dengan Software SPSS, pada Artikel di Jurnal Nasional (2 Artikel)",
 
 
 
 "Aplikasi Vector Auto Regression (VAR) dengan Software STATA, pada Artikel di Jurnal Nasional (1 Artikel)",
 
 
 
 
 "Aplikasi Vector Error Correction Model (VECM) dengan Software EViews, pada Artikel di Jurnal Nasional (1 Artikel)"
 
 
 
 
 
                    
     
                    
                    
                    
                 
                    )
    
    
    
  }
  
  
  output$radio_button_pilih_topik <- renderUI({
    
    
    
    
    
    
    radioButtons(session$ns("terpilih_topik_paper"), 
                       label="Pilih Topik:", choices = c(nama_topik()), 
                       selected=c("Artikel Jurnal yang Menggunakan Metode Analisis Data Confirmatory Factor Analysis (CFA) (6 Artikel)"), inline = FALSE)
    
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  #########################
  #########################
  
  
  nama_variabel_artikel_jurnal_yang_menggunakan_cfa <- function()
  {
    
    dat <- read_xlsx("Artikel Jurnal yang Menggunakan CFA.xlsx")
    dat <- as.data.frame(dat)
    
    nama <- colnames(dat)
    
    return(nama)
    
    
  }
  
  
  
  
  
  
  
  output$buka_pemilihan_informasi_artikel_jurnal_yang_menggunakan_cfa <- renderUI({
    
    
      
      if(input$terpilih_topik_paper == "Artikel Jurnal yang Menggunakan Metode Analisis Data Confirmatory Factor Analysis (CFA) (6 Artikel)")
      {
      
      
      checkboxGroupInput(session$ns("terpilih_variabel_artikel_jurnal_yang_menggunakan_cfa"), 
                         label="Pilih Variabel:", choices = c(nama_variabel_artikel_jurnal_yang_menggunakan_cfa()), 
                         selected=c("Jurnal", "Judul", "Variabel", "Ada Gambar Kerangka Penelitian?", "Software yang Digunakan" ), inline = TRUE)
        
        
      }
      
      
  
  })
  
  
  
  
  
  ##################
  
  
  
  
  
  output$buka_data_artikel_jurnal_yang_menggunakan_cfa <- DT::renderDT({
    
    
    if(input$terpilih_topik_paper == "Artikel Jurnal yang Menggunakan Metode Analisis Data Confirmatory Factor Analysis (CFA) (6 Artikel)")
    {
   
    dat <- read_xlsx("Artikel Jurnal yang Menggunakan CFA.xlsx")
    dat <- as.data.frame(dat)
    
    nama <- colnames(dat)
    
    
    terpilih_variabel_artikel_jurnal_yang_menggunakan_cfa <- input$terpilih_variabel_artikel_jurnal_yang_menggunakan_cfa
    
    dat_baru <- dat[c(terpilih_variabel_artikel_jurnal_yang_menggunakan_cfa)]
    
    print(dat_baru)
    
    
    }

    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  #########################
  #########################
  
  
  nama_variabel_artikel_jurnal_aplikasi_cbsem_amos_tanpa_normalitas_scopus <- function()
  {
    
    dat <- read_xlsx("aplikasi cbsem amos tanpa asumsi normalitas scopus.xlsx")
    dat <- as.data.frame(dat)
    
    nama <- colnames(dat)
    
    return(nama)
    
    
  }
  
  
  
  
  
  
  
  output$buka_pemilihan_informasi_artikel_jurnal_aplikasi_cbsem_amos_tanpa_normalitas_scopus <- renderUI({
    
    
    
    if(input$terpilih_topik_paper == "Artikel Jurnal Aplikasi Covariance Based Structural Equation Modeling (CB-SEM) dengan Software AMOS, tanpa Uji Normalitas, yang Terindeks Scopus (10 Artikel)")
    {
      
      
      checkboxGroupInput(session$ns("terpilih_variabel_artikel_jurnal_aplikasi_cbsem_amos_tanpa_normalitas_scopus"), 
                         label="Pilih Variabel:", choices = c(nama_variabel_artikel_jurnal_aplikasi_cbsem_amos_tanpa_normalitas_scopus()), 
                         selected=c("Jurnal", "Judul", "Terindeks Scopus", "Uji-Uji Goodness of Fit", "Ada Melakukan Uji Normalitas" ), inline = TRUE)
      
      
    }
    
    
    
  })
  
  
  
  
  
  ##################
  
  
  
  
  
  output$buka_data_artikel_jurnal_aplikasi_cbsem_amos_tanpa_normalitas_scopus <- DT::renderDT({
    
    
    if(input$terpilih_topik_paper == "Artikel Jurnal Aplikasi Covariance Based Structural Equation Modeling (CB-SEM) dengan Software AMOS, tanpa Uji Normalitas, yang Terindeks Scopus (10 Artikel)")
    {
      
      dat <- read_xlsx("aplikasi cbsem amos tanpa asumsi normalitas scopus.xlsx")
      dat <- as.data.frame(dat)
      
      nama <- colnames(dat)
      
      
      terpilih_variabel_artikel_jurnal_aplikasi_cbsem_amos_tanpa_normalitas_scopus <- input$terpilih_variabel_artikel_jurnal_aplikasi_cbsem_amos_tanpa_normalitas_scopus
      
      dat_baru <- dat[c(terpilih_variabel_artikel_jurnal_aplikasi_cbsem_amos_tanpa_normalitas_scopus)]
      
      print(dat_baru)
      
      
    }
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  #########################
  #########################
  
  
  nama_variabel_aplikasi_cbsem_dengan_amos_jurnal_nasional <- function()
  {
    
    dat <- read_xlsx("Aplikasi CBSEM dengan Software AMOS, Jurnal Nasional.xlsx")
    dat <- as.data.frame(dat)
    
    nama <- colnames(dat)
    
    return(nama)
    
    
  }
  
  
  
  
  
  
  
  output$buka_pemilihan_informasi_aplikasi_cbsem_dengan_amos_jurnal_nasional <- renderUI({
    
    
    
    if(input$terpilih_topik_paper == "Aplikasi CB-SEM dengan Software AMOS, pada Artikel di Jurnal Nasional (3 Artikel)")
    {
      
      
      checkboxGroupInput(session$ns("terpilih_variabel_aplikasi_cbsem_dengan_amos_jurnal_nasional"), 
                         label="Pilih Variabel:", choices = c(nama_variabel_aplikasi_cbsem_dengan_amos_jurnal_nasional()), 
                         selected=c("Jurnal", "Judul", "Informasi (1)", "Author"), inline = TRUE)
      
      
    }
    
    
    
  })
  
  
  
  
  
  ##################
  
  
  
  
  
  output$buka_data_aplikasi_cbsem_dengan_amos_jurnal_nasional <- DT::renderDT({
    
    
    if(input$terpilih_topik_paper == "Aplikasi CB-SEM dengan Software AMOS, pada Artikel di Jurnal Nasional (3 Artikel)")
    {
      
      dat <- read_xlsx("Aplikasi CBSEM dengan Software AMOS, Jurnal Nasional.xlsx")
      dat <- as.data.frame(dat)
      
      nama <- colnames(dat)
      
      
      terpilih_variabel_aplikasi_cbsem_dengan_amos_jurnal_nasional <- input$terpilih_variabel_aplikasi_cbsem_dengan_amos_jurnal_nasional
      
      dat_baru <- dat[c(terpilih_variabel_aplikasi_cbsem_dengan_amos_jurnal_nasional)]
      
      print(dat_baru)
      
      
    }
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  #########################
  #########################
  
  
  nama_variabel_aplikasi_cbsem_dengan_lisrel_jurnal_nasional <- function()
  {
    
    dat <- read_xlsx("Aplikasi CBSEM dengan Software LISREL, Jurnal Nasional.xlsx")
    dat <- as.data.frame(dat)
    
    nama <- colnames(dat)
    
    return(nama)
    
    
  }
  
  
  
  
  
  
  
  output$buka_pemilihan_informasi_aplikasi_cbsem_dengan_lisrel_jurnal_nasional <- renderUI({
    
    
    
    if(input$terpilih_topik_paper == "Aplikasi CB-SEM dengan Software LISREL, pada Artikel di Jurnal Nasional (3 Artikel)")
    {
      
      
      checkboxGroupInput(session$ns("terpilih_variabel_aplikasi_cbsem_dengan_lisrel_jurnal_nasional"), 
                         label="Pilih Variabel:", choices = c(nama_variabel_aplikasi_cbsem_dengan_lisrel_jurnal_nasional()), 
                         selected=c("Jurnal", "Judul", "Informasi (1)", "Author"), inline = TRUE)
      
      
    }
    
    
    
  })
  
  
  
  
  
  ##################
  
  
  
  
  
  output$buka_data_aplikasi_cbsem_dengan_lisrel_jurnal_nasional <- DT::renderDT({
    
    
    if(input$terpilih_topik_paper == "Aplikasi CB-SEM dengan Software LISREL, pada Artikel di Jurnal Nasional (3 Artikel)")
    {
      
      dat <- read_xlsx("Aplikasi CBSEM dengan Software LISREL, Jurnal Nasional.xlsx")
      dat <- as.data.frame(dat)
      
      nama <- colnames(dat)
      
      
      terpilih_variabel_aplikasi_cbsem_dengan_lisrel_jurnal_nasional <- input$terpilih_variabel_aplikasi_cbsem_dengan_lisrel_jurnal_nasional
      
      dat_baru <- dat[c(terpilih_variabel_aplikasi_cbsem_dengan_lisrel_jurnal_nasional)]
      
      print(dat_baru)
      
      
    }
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  #########################
  #########################
  
  
  nama_variabel_aplikasi_ancova_dengan_spss_jurnal_nasional <- function()
  {
    
    dat <- read_xlsx("Aplikasi ANCOVA dengan Software SPSS Jurnal Nasional.xlsx")
    dat <- as.data.frame(dat)
    
    nama <- colnames(dat)
    
    return(nama)
    
    
  }
  
  
  
  
  
  
  
  output$buka_pemilihan_informasi_aplikasi_ancova_dengan_spss_jurnal_nasional <- renderUI({
    
    
    
    if(input$terpilih_topik_paper == "Aplikasi Analysis of Covariance (ANCOVA) dengan Software SPSS, pada Artikel di Jurnal Nasional (1 Artikel)")
    {
      
      
      checkboxGroupInput(session$ns("terpilih_variabel_aplikasi_ancova_dengan_spss_jurnal_nasional"), 
                         label="Pilih Variabel:", choices = c(nama_variabel_aplikasi_ancova_dengan_spss_jurnal_nasional()), 
                         selected=c("Jurnal", "Judul", "Informasi (1)", "Author"), inline = TRUE)
      
      
    }
    
    
    
  })
  
  
  
  
  
  ##################
  
  
  
  
  
  output$buka_data_aplikasi_aplikasi_ancova_dengan_spss_jurnal_nasional <- DT::renderDT({
    
    
    if(input$terpilih_topik_paper == "Aplikasi Analysis of Covariance (ANCOVA) dengan Software SPSS, pada Artikel di Jurnal Nasional (1 Artikel)")
    {
      
      dat <- read_xlsx("Aplikasi ANCOVA dengan Software SPSS Jurnal Nasional.xlsx")
      dat <- as.data.frame(dat)
      
      nama <- colnames(dat)
      
      
      terpilih_variabel_aplikasi_ancova_dengan_spss_jurnal_nasional <- input$terpilih_variabel_aplikasi_ancova_dengan_spss_jurnal_nasional
      
      dat_baru <- dat[c(terpilih_variabel_aplikasi_ancova_dengan_spss_jurnal_nasional)]
      
      print(dat_baru)
      
      
    }
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  #########################
  #########################
  
  
  nama_variabel_aplikasi_regresi_datapanel_eviews_jurnalnasional <- function()
  {
    
    dat <- read_xlsx("Aplikasi Regresi Data Panel dengan Software EViews.xlsx")
    dat <- as.data.frame(dat)
    
    nama <- colnames(dat)
    
    return(nama)
    
    
  }
  
  
  
  
  
  
  
  output$buka_pemilihan_informasi_aplikasi_regresi_datapanel_eviews_jurnalnasional <- renderUI({
    
    
    
    if(input$terpilih_topik_paper == "Aplikasi Regresi Data Panel dengan Software EViews, pada Artikel di Jurnal Nasional (1 Artikel)")
    {
      
      
      checkboxGroupInput(session$ns("terpilih_variabel_aplikasi_regresi_datapanel_eviews_jurnalnasional"), 
                         label="Pilih Variabel:", choices = c(nama_variabel_aplikasi_regresi_datapanel_eviews_jurnalnasional()), 
                         selected=c("Jurnal", "Judul", "Informasi (1)", "Author"), inline = TRUE)
      
      
    }
    
    
    
  })
  
  
  
  
  
  ##################
  
  
  
  
  
  output$buka_data_aplikasi_aplikasi_regresi_datapanel_eviews_jurnalnasional <- DT::renderDT({
    
    
    if(input$terpilih_topik_paper == "Aplikasi Regresi Data Panel dengan Software EViews, pada Artikel di Jurnal Nasional (1 Artikel)")
    {
      
      dat <- read_xlsx("Aplikasi Regresi Data Panel dengan Software EViews.xlsx")
      dat <- as.data.frame(dat)
      
      nama <- colnames(dat)
      
      
      terpilih_variabel_aplikasi_regresi_datapanel_eviews_jurnalnasional <- input$terpilih_variabel_aplikasi_regresi_datapanel_eviews_jurnalnasional
      
      dat_baru <- dat[c(terpilih_variabel_aplikasi_regresi_datapanel_eviews_jurnalnasional)]
      
      print(dat_baru)
      
      
    }
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  #########################
  #########################
  
  
  nama_variabel_aplikasi_regresi_datapanel_stata_jurnalnasional <- function()
  {
    
    dat <- read_xlsx("Aplikasi Regresi Data Panel dengan Software STATA.xlsx")
    dat <- as.data.frame(dat)
    
    nama <- colnames(dat)
    
    return(nama)
    
    
  }
  
  
  
  
  
  
  
  output$buka_pemilihan_informasi_aplikasi_regresi_datapanel_stata_jurnalnasional <- renderUI({
    
    
    
    if(input$terpilih_topik_paper == "Aplikasi Regresi Data Panel dengan Software STATA, pada Artikel di Jurnal Nasional (1 Artikel)")
    {
      
      
      checkboxGroupInput(session$ns("terpilih_variabel_aplikasi_regresi_datapanel_stata_jurnalnasional"), 
                         label="Pilih Variabel:", choices = c(nama_variabel_aplikasi_regresi_datapanel_stata_jurnalnasional()), 
                         selected=c("Jurnal", "Judul", "Informasi (1)", "Author"), inline = TRUE)
      
      
    }
    
    
    
  })
  
  
  
  
  
  ##################
  
  
  
  
  
  output$buka_data_aplikasi_aplikasi_regresi_datapanel_stata_jurnalnasional <- DT::renderDT({
    
    
    if(input$terpilih_topik_paper == "Aplikasi Regresi Data Panel dengan Software STATA, pada Artikel di Jurnal Nasional (1 Artikel)")
    {
      
      dat <- read_xlsx("Aplikasi Regresi Data Panel dengan Software STATA.xlsx")
      dat <- as.data.frame(dat)
      
      nama <- colnames(dat)
      
      
      terpilih_variabel_aplikasi_regresi_datapanel_stata_jurnalnasional <- input$terpilih_variabel_aplikasi_regresi_datapanel_stata_jurnalnasional
      
      dat_baru <- dat[c(terpilih_variabel_aplikasi_regresi_datapanel_stata_jurnalnasional)]
      
      print(dat_baru)
      
      
    }
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  #########################
  #########################
  
  
  nama_variabel_aplikasi_2sls_stata_jurnalnasional <- function()
  {
    
    dat <- read_xlsx("Aplikasi Two Stage Least Squares 2SLS dengan Software STATA.xlsx")
    dat <- as.data.frame(dat)
    
    nama <- colnames(dat)
    
    return(nama)
    
    
  }
  
  
  
  
  
  
  
  output$buka_pemilihan_informasi_aplikasi_2sls_stata_jurnalnasional <- renderUI({
    
    
    
    if(input$terpilih_topik_paper == "Aplikasi Two Stage Least Squares (2SLS) dengan Software STATA, pada Artikel di Jurnal Nasional (1 Artikel)")
    {
      
      
      checkboxGroupInput(session$ns("terpilih_variabel_aplikasi_2sls_stata_jurnalnasional"), 
                         label="Pilih Variabel:", choices = c(nama_variabel_aplikasi_2sls_stata_jurnalnasional()), 
                         selected=c("Jurnal", "Judul", "Informasi (1)", "Author"), inline = TRUE)
      
      
    }
    
    
    
  })
  
  
  
  
  
  ##################
  
  
  
  
  
  output$buka_data_aplikasi_aplikasi_2sls_stata_jurnalnasional <- DT::renderDT({
    
    
    if(input$terpilih_topik_paper == "Aplikasi Two Stage Least Squares (2SLS) dengan Software STATA, pada Artikel di Jurnal Nasional (1 Artikel)")
    {
      
      dat <- read_xlsx("Aplikasi Two Stage Least Squares 2SLS dengan Software STATA.xlsx")
      dat <- as.data.frame(dat)
      
      nama <- colnames(dat)
      
      
      terpilih_variabel_aplikasi_2sls_stata_jurnalnasional <- input$terpilih_variabel_aplikasi_2sls_stata_jurnalnasional
      
      dat_baru <- dat[c(terpilih_variabel_aplikasi_2sls_stata_jurnalnasional)]
      
      print(dat_baru)
      
      
    }
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  #########################
  #########################
  
  
  nama_variabel_aplikasi_manova_spss_jurnalnasional <- function()
  {
    
    dat <- read_xlsx("Aplikasi MANOVA dengan Software SPSS Jurnal Nasional.xlsx")
    dat <- as.data.frame(dat)
    
    nama <- colnames(dat)
    
    return(nama)
    
    
  }
  
  
  
  
  
  
  
  output$buka_pemilihan_informasi_aplikasi_manova_spss_jurnalnasional <- renderUI({
    
    
    
    if(input$terpilih_topik_paper == "Aplikasi Multivariate Analysis of Variance (MANOVA) dengan Software SPSS, pada Artikel di Jurnal Nasional (2 Artikel)")
    {
      
      
      checkboxGroupInput(session$ns("terpilih_variabel_aplikasi_manova_spss_jurnalnasional"), 
                         label="Pilih Variabel:", choices = c(nama_variabel_aplikasi_manova_spss_jurnalnasional()), 
                         selected=c("Jurnal", "Judul", "Informasi (1)", "Author"), inline = TRUE)
      
      
    }
    
    
    
  })
  
  
  
  
  
  ##################
  
  
  
  
  
  output$buka_data_aplikasi_aplikasi_manova_spss_jurnalnasional <- DT::renderDT({
    
    
    if(input$terpilih_topik_paper == "Aplikasi Multivariate Analysis of Variance (MANOVA) dengan Software SPSS, pada Artikel di Jurnal Nasional (2 Artikel)")
    {
      
      dat <- read_xlsx("Aplikasi MANOVA dengan Software SPSS Jurnal Nasional.xlsx")
      dat <- as.data.frame(dat)
      
      nama <- colnames(dat)
      
      
      terpilih_variabel_aplikasi_manova_spss_jurnalnasional <- input$terpilih_variabel_aplikasi_manova_spss_jurnalnasional
      
      dat_baru <- dat[c(terpilih_variabel_aplikasi_manova_spss_jurnalnasional)]
      
      print(dat_baru)
      
      
    }
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  #########################
  #########################
  
  
  nama_variabel_aplikasi_var_stata_jurnalnasional <- function()
  {
    
    dat <- read_xlsx("Aplikasi VAR dengan Software STATA Jurnal Nasional.xlsx")
    dat <- as.data.frame(dat)
    
    nama <- colnames(dat)
    
    return(nama)
    
    
  }
  
  
  
  
  
  
  
  output$buka_pemilihan_informasi_aplikasi_var_stata_jurnalnasional <- renderUI({
    
    
    
    if(input$terpilih_topik_paper == "Aplikasi Vector Auto Regression (VAR) dengan Software STATA, pada Artikel di Jurnal Nasional (1 Artikel)")
    {
      
      
      checkboxGroupInput(session$ns("terpilih_variabel_aplikasi_var_stata_jurnalnasional"), 
                         label="Pilih Variabel:", choices = c(nama_variabel_aplikasi_var_stata_jurnalnasional()), 
                         selected=c("Jurnal", "Judul", "Informasi (1)", "Author"), inline = TRUE)
      
      
    }
    
    
    
  })
  
  
  
  
  
  ##################
  
  
  
  
  
  output$buka_data_aplikasi_aplikasi_var_stata_jurnalnasional <- DT::renderDT({
    
    
    if(input$terpilih_topik_paper == "Aplikasi Vector Auto Regression (VAR) dengan Software STATA, pada Artikel di Jurnal Nasional (1 Artikel)")
    {
      
      dat <- read_xlsx("Aplikasi VAR dengan Software STATA Jurnal Nasional.xlsx")
      dat <- as.data.frame(dat)
      
      nama <- colnames(dat)
      
      
      terpilih_variabel_aplikasi_var_stata_jurnalnasional <- input$terpilih_variabel_aplikasi_var_stata_jurnalnasional
      
      dat_baru <- dat[c(terpilih_variabel_aplikasi_var_stata_jurnalnasional)]
      
      print(dat_baru)
      
      
    }
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  #########################
  #########################
  
  
  nama_variabel_aplikasi_vecm_eviews_jurnalnasional <- function()
  {
    
    dat <- read_xlsx("Aplikasi VECM dengan Software EViews Jurnal Nasional.xlsx")
    dat <- as.data.frame(dat)
    
    nama <- colnames(dat)
    
    return(nama)
    
    
  }
  
  
  
  
  
  
  
  output$buka_pemilihan_informasi_aplikasi_vecm_eviews_jurnalnasional <- renderUI({
    
    
    
    if(input$terpilih_topik_paper == "Aplikasi Vector Error Correction Model (VECM) dengan Software EViews, pada Artikel di Jurnal Nasional (1 Artikel)")
    {
      
      
      checkboxGroupInput(session$ns("terpilih_variabel_aplikasi_vecm_eviews_jurnalnasional"), 
                         label="Pilih Variabel:", choices = c(nama_variabel_aplikasi_vecm_eviews_jurnalnasional()), 
                         selected=c("Jurnal", "Judul", "Informasi (1)", "Author"), inline = TRUE)
      
      
    }
    
    
    
  })
  
  
  
  
  
  ##################
  
  
  
  
  
  output$buka_data_aplikasi_aplikasi_vecm_eviews_jurnalnasional <- DT::renderDT({
    
    
    if(input$terpilih_topik_paper == "Aplikasi Vector Error Correction Model (VECM) dengan Software EViews, pada Artikel di Jurnal Nasional (1 Artikel)")
    {
      
      dat <- read_xlsx("Aplikasi VECM dengan Software EViews Jurnal Nasional.xlsx")
      dat <- as.data.frame(dat)
      
      nama <- colnames(dat)
      
      
      terpilih_variabel_aplikasi_vecm_eviews_jurnalnasional <- input$terpilih_variabel_aplikasi_vecm_eviews_jurnalnasional
      
      dat_baru <- dat[c(terpilih_variabel_aplikasi_vecm_eviews_jurnalnasional)]
      
      print(dat_baru)
      
      
    }
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
  
} #akhir dari modul_literature_review_server

#akhir dari modul_literature_review_server
#akhir dari modul_literature_review_server
#akhir dari modul_literature_review_server

















































































ui <- fluidPage(
  
  
  #includeHTML("intro_home.html"),
  
  
  uiOutput("modul_literature_review"),
  
  
  br()
  
) #Akhir dari UI











server <- function(input, output) {
  
  
  
  
  
  output$modul_literature_review <- renderUI({
    
    
    
    #source("module//modul_literature_review.R")
    callModule(module = modul_literature_review_server, id = "modul_literature_review")
    modul_literature_review_ui(id = "modul_literature_review")
    
    
    
  })
  
  
  
  
  
  
  
  
  
  
  
} #Akhir dari server










shinyApp(ui, server)














