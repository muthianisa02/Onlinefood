library(shiny)
ui <- fluidPage(titlePanel("Jumlahan dua bilangan bulat"),
                #membuat kolom input pengisian
                sidebarLayout(
                  sidebarPanel(
                    textInput("satu", "bilangan bulat pertama"),
                    textInput("dua", "bilangan bulat kedua"),
                    textInput("tiga", "bilangan bulat ketiga"),
                    actionButton("hitung","Hitung")
                  ),
                  #tunjukkan hasilnya
                  mainPanel(
                    tags$h5('jumlahnya adalah:'),
                    verbatimTextOutput("sum"),

                    tags$h5("reratanya adalah:"),
                    verbatimTextOutput("mean")

                  )
                )
)
server <- function(input, output, session) {
  #jika tanda Tambah diklik maka jalankan reaktif
  observeEvent( input$hitung,{
    x<-as.numeric(input$satu)
    y<-as.numeric(input$dua)
    z<-as.numeric(input$tiga)
    #reactive expression
    n<-x+y+z
    m<-n/3
    output$sum<-renderPrint(n)
    output$mean<-renderPrint(m)

  }
  )
}
# Run the application
shinyApp(ui = ui, server = server)
