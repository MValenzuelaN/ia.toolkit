#-----------------------------------------------------------------------------
# IA TOOLKIT PARA ANÁLISIS DE CÓDIGO CON GEMINI EN R
#-----------------------------------------------------------------------------
# Propósito: Este script define un conjunto de herramientas para interactuar
#            con la API de Gemini, incluyendo seguimiento de tokens, cacheo
#            y funciones para analizar archivos de código R.
#
# Instrucciones: Este archivo solo contiene las definiciones. No se ejecuta
#                directamente. Se carga en otros scripts mediante source().
#
# Versión: 1
# Autor: Matías Valenzuela Nuche
#-----------------------------------------------------------------------------


#------------------------------------------------------------------------------
# GUÍA DE USO Y PANEL DE CONTROL PARA IA TOOLKIT
#-----------------------------------------------------------------------------

#-----------------------------------------------------------------------------
# --- PASO 1: CARGA Y CONFIGURACIÓN INICIAL ---
#-----------------------------------------------------------------------------

# 1.1: Carga tu librería personal con todas las herramientas ("clase 6 de R", etc.).
#      Asegúrate de que el archivo 'ia_toolkit.R' esté en el mismo directorio.
#
# > source("ia_toolkit.R")


# >>> El bloque que sigue solo aplica si no tiene añadida la clave de la API

# 1.2.1: Abrir archivo .Renviron para añadir la API: La forma más sencilla
#        de editar este archivo es utilizando la función edit_r_environ() del
#        paquete usethis. Si no tiene usethis instalado, puede instalarlo con
#        install.packages("usethis").
#
# > usethis::edit_r_environ()
# 
# 1.2.2: Añadir la clave API: En el archivo .Renviron que se ha abierto,
#        añada una nueva línea con su clave API de Gemini. ellmer puede
#        utilizar la variable GOOGLE_API_KEY (caso de usar Gemini).
#        Reemplace "SU_CLAVE_API_DE_GEMINI_AQUI" con su clave real. Guarde
#        el archivo y ciérrelo.
#
# > GOOGLE_API_KEY= SU_CLAVE_API_DE_GEMINI_AQUI
#
# 1.2.3: Reiniciar RStudio: Para que los cambios en el archivo .Renviron
#        surtan efecto, es esencial reiniciar la sesión de R. La forma más
#        segura de hacerlo es cerrar y volver a abrir RStudio.

# <<< Solo si no tiene añadida la clave de la API (fin del bloque)


# 1.3: Crea el objeto de conexión base a la API de Gemini, especificando
#      el modelo y los parámetros deseados.
#
# > chat_gemini <- chat_google_gemini(
# >   model = "gemini-2.0-flash",
# >   params = list(temperature = 0.2, max_output_tokens = 2000)
# > )

# 1.4: Crea la instancia del 'tracker' que añade el conteo de tokens, el
#      cacheo de respuestas y la lógica de reseteo. Este es el objeto
#      que usarás para interactuar con la IA.
#
# > tracker <- TrackedGeminiChat$new(chat_gemini, cache_calls = TRUE)

#-----------------------------------------------------------------------------
# --- PASO 2: EJECUTAR ANÁLISIS (ELEGIR UNA DE LAS SIGUIENTES OPCIONES) ---
#-----------------------------------------------------------------------------

# --- OPCIÓN A: PREGUNTA GENERAL DIRECTA ---
#
# Propósito: Ideal para consultas rápidas que no dependen de un archivo externo.
#            Usa el método `$send()` directamente desde el objeto tracker.
#
# Ejemplo:
#
# > tracker$send("¿Cuáles son las 5 librerías más importantes del Tidyverse y por qué?")

#-----------------------------------------------------------------------------

# --- OPCIÓN B: ANÁLISIS DE UN SCRIPT EXTERNO (DEBE ESTAR EN LA MISMA CARPETA)---
#
# Propósito: Utiliza la función maestra 'analizar_script_ia' para realizar
#            revisiones de código de un archivo .R de diferentes maneras.
#
# El prompt por defecto es: "Analiza el siguiente script de R y sugiere mejoras de eficiencia:"

#   CASO B.1: Analizar el script completo, incluyendo sus comentarios.
#             Esto le da a la IA el máximo contexto.
#
# > analizar_script_ia(file_path = "black_scholes.R", tracker_obj = tracker)

#   CASO B.2: Analizar el script completo, pero eliminando los comentarios.
#             Útil para ahorrar tokens o para un análisis puramente sintáctico.
#
# > analizar_script_ia(file_path = "black_scholes.R", tracker_obj = tracker, limpiar_comentarios = TRUE)

#   CASO B.3: Analizar solo una parte del script (hasta un marcador), con comentarios.
#             Perfecto para enfocarse en una sección específica de un archivo largo.
#
# > analizar_script_ia(file_path = "black_scholes.R", tracker_obj = tracker, stop_marker = "# Gráfico 2: Retrato de fase")

#   CASO B.4: Pedir una tarea diferente (ej. documentar) y sin comentarios.
#             Muestra cómo cambiar el prompt por defecto para realizar otras tareas.
#
# > analizar_script_ia(
# >   file_path = "black_scholes.R", 
# >   tracker_obj = tracker,
# >   prompt_base = "Genera documentación en formato roxygen2 para las funciones de este script.",
# >   limpiar_comentarios = TRUE
# > )

#-----------------------------------------------------------------------------


# --- DEPENDENCIAS DEL TOOLKIT ---
# Se asegura de que las librerías necesarias estén disponibles.
if (!require("ellmer")) install.packages("ellmer")
if (!require("memoise")) install.packages("memoise")
if (!require("R6")) install.packages("R6")

library(ellmer)  # Para interactuar con la API de Gemini.
library(memoise) # Para cachear (guardar) resultados y evitar llamadas repetidas.
library(R6)      # Para crear la clase del objeto de seguimiento.

#-----------------------------------------------------------------------------
# --- DEFINICIÓN DE LA CLASE R6 PARA EL SEGUIMIENTO ---
#-----------------------------------------------------------------------------
# R6 nos permite crear un "molde" (clase) para objetos que contienen sus propios
# datos (campos) y funciones (métodos), encapsulando toda la lógica.
TrackedGeminiChat <- R6Class("TrackedGeminiChat",
                             # 'public' contiene los métodos y campos a los que podemos acceder desde fuera del objeto.
                             public = list(
                               
                               #' @description Inicializa el objeto de seguimiento.
                               #' @param chat_object El objeto base de 'ellmer' (ej. chat_gemini).
                               #' @param reset_interval_secs El tiempo en segundos para reiniciar el contador.
                               #' @param cache_calls TRUE para activar el cacheo de respuestas.
                               initialize = function(chat_object, reset_interval_secs = 60, cache_calls = TRUE) {
                                 # Almacena el objeto de ellmer dentro de nuestro objeto (en la sección 'private').
                                 private$ellmer_chat_obj <- chat_object
                                 # Almacena el intervalo de reseteo.
                                 private$reset_interval_secs <- reset_interval_secs
                                 # Almacena la preferencia de usar cache.
                                 private$use_caching <- cache_calls
                                 
                                 # Si el cacheo está activado, crea una versión "memoised" de la función de chat.
                                 # Esto significa que guardará los resultados de las llamadas.
                                 if (private$use_caching) {
                                   # 'memoise' envuelve la función de chat para que recuerde las respuestas a prompts ya vistos.
                                   private$cached_chat_fn <- memoise(function(prompt) {
                                     private$ellmer_chat_obj$chat(prompt)
                                   })
                                 }
                               },
                               
                               #' @description Envía un prompt al modelo, manejando el seguimiento de tokens.
                               #' @param prompt El texto de la pregunta para el modelo.
                               #' @return La respuesta del modelo como texto, o un objeto de error si la llamada falla.
                               send = function(prompt) {
                                 # Llama al método privado que contiene la lógica principal.
                                 # Esto es una buena práctica para organizar el código dentro de la clase.
                                 private$execute_chat_with_tracking(prompt)
                               },
                               
                               #' @description Obtiene el conteo actual de tokens acumulados en el ciclo.
                               #' @return Un número entero con el total de tokens.
                               get_current_count = function() {
                                 return(private$token_count)
                               },
                               
                               #' @description Reinicia manualmente el contador de tokens y el ciclo de tiempo.
                               reset_manually = function() {
                                 message("Contador de tokens reiniciado manualmente.")
                                 private$token_count <- 0
                                 private$first_use_timestamp <- NULL
                               }
                             ),
                             
                             # 'private' contiene campos y métodos internos que el objeto usa para funcionar,
                             # pero que no son accesibles directamente desde fuera. Esto protege la integridad del objeto.
                             private = list(
                               # --- Campos privados (datos internos del objeto) ---
                               ellmer_chat_obj = NULL,      # Guardará el objeto de chat de ellmer.
                               token_count = 0,             # El contador de tokens acumulados.
                               first_use_timestamp = NULL,  # La marca de tiempo de la primera llamada del ciclo.
                               reset_interval_secs = 60,    # El intervalo para el reseteo.
                               use_caching = TRUE,          # Flag para saber si se debe usar cache.
                               cached_chat_fn = NULL,       # Almacenará la función con cacheo.
                               
                               # --- Métodos privados (funciones internas del objeto) ---
                               
                               #' @description Estima los tokens de un texto.
                               #' @param text El texto a analizar.
                               #' @return El número estimado de tokens.
                               estimate_tokens = function(text) {
                                 # Si el texto es nulo, no es un carácter o está vacío, devuelve 0.
                                 if (is.null(text) || !is.character(text) || nchar(text) == 0) {
                                   return(0)
                                 }
                                 # Aproximación: 1 token ~ 4 caracteres. Redondea hacia arriba para ser conservador.
                                 return(ceiling(nchar(text) / 4))
                               },
                               
                               #' @description Ejecuta la lógica de seguimiento y la llamada a la API.
                               #' @param prompt El texto de la pregunta.
                               #' @return La respuesta del modelo o un objeto de error.
                               execute_chat_with_tracking = function(prompt) {
                                 # Obtiene la hora actual para la lógica de tiempo.
                                 current_time <- Sys.time()
                                 
                                 # Comprueba si el ciclo de tiempo debe reiniciarse.
                                 if (is.null(private$first_use_timestamp) || 
                                     (as.numeric(difftime(current_time, private$first_use_timestamp, units = "secs")) > private$reset_interval_secs)) {
                                   
                                   # Mensaje informativo para el usuario.
                                   message(sprintf("Iniciando nuevo ciclo de %.0f segundos para el conteo de tokens.", private$reset_interval_secs))
                                   # Guarda la nueva marca de tiempo de inicio.
                                   private$first_use_timestamp <- current_time
                                   # Reinicia el contador de tokens a cero.
                                   private$token_count <- 0
                                 }
                                 
                                 # Estima los tokens del prompt de entrada.
                                 tokens_input <- private$estimate_tokens(prompt)
                                 
                                 # Variable para guardar la respuesta.
                                 response <- NULL
                                 # Variable para el error, si ocurre.
                                 error_occurred <- NULL
                                 
                                 # Bloque tryCatch para manejar errores de la API de forma segura.
                                 tryCatch({
                                   # Si el cacheo está activado, usa la función con "memoria".
                                   if (private$use_caching && !is.null(private$cached_chat_fn)) {
                                     response <- private$cached_chat_fn(prompt)
                                   } else {
                                     # Si no, usa la llamada directa.
                                     response <- private$ellmer_chat_obj$chat(prompt)
                                   }
                                 }, error = function(e) {
                                   # Si ocurre un error en la llamada a la API, se captura aquí.
                                   message("ERROR: La llamada a la API ha fallado. No se contarán los tokens de salida.")
                                   # Guarda el mensaje de error.
                                   error_occurred <<- e
                                 })
                                 
                                 # Si la llamada a la API falló, devuelve el error.
                                 if (!is.null(error_occurred)) {
                                   return(error_occurred)
                                 }
                                 
                                 # Estima los tokens de la respuesta (salida).
                                 tokens_output <- private$estimate_tokens(response)
                                 
                                 # Calcula el total de tokens para esta llamada específica.
                                 total_tokens_this_call <- tokens_input + tokens_output
                                 # Suma los tokens de esta llamada al contador acumulado del ciclo.
                                 private$token_count <- private$token_count + total_tokens_this_call
                                 
                                 # Imprime un mensaje de estado detallado en la consola.
                                 message(
                                   sprintf(
                                     "Tokens estimados (Entrada/Salida): %d / %d | Total esta llamada: %d | Acumulado en el ciclo: %d",
                                     tokens_input, tokens_output, total_tokens_this_call, private$token_count
                                   )
                                 )
                                 
                                 # Devuelve la respuesta obtenida del modelo.
                                 return(response)
                               }
                             )
)

#-----------------------------------------------------------------------------
# --- DEFINICIÓN DE FUNCIONES AUXILIARES ---
#-----------------------------------------------------------------------------

#' @title Limpiar Código R
#' @description Una función que toma líneas de código R y elimina los comentarios
#' y las líneas vacías resultantes.
#' @param lineas_de_codigo Un vector de caracteres, donde cada elemento es una línea de código.
#' @return Un vector de caracteres con el código limpio.
limpiar_codigo <- function(lineas_de_codigo) {
  # 1. Elimina comentarios: Para cada línea, sustituye el patrón que empieza con '#'
  #    hasta el final de la línea por una cadena vacía "".
  lineas_sin_comentarios <- sub("#.*$", "", lineas_de_codigo)
  
  # 2. Elimina espacios en blanco residuales al inicio y al final de cada línea.
  lineas_recortadas <- trimws(lineas_sin_comentarios)
  
  # 3. Elimina las líneas que ahora están completamente vacías.
  lineas_finales <- lineas_recortadas[lineas_recortadas != ""]
  
  return(lineas_finales)
}

#' @title Función Maestra para Analizar Scripts con IA
#' @description Lee un script de R, lo procesa según los parámetros y envía
#'   el contenido a Gemini para su análisis.
#'
#' @param file_path La ruta al script de R que se va a analizar.
#' @param tracker_obj El objeto de la clase TrackedGeminiChat ya inicializado.
#' @param prompt_base El texto de la pregunta o análisis que se quiere realizar.
#' @param limpiar_comentarios Un booleano (TRUE/FALSE). Si es TRUE, elimina los comentarios.
#' @param stop_marker Un texto opcional. Si se proporciona, el análisis se detiene en esta línea.
#'
#' @return La respuesta del modelo de IA.

analizar_script_ia <- function(file_path, 
                               tracker_obj, 
                               prompt_base = "Analiza el siguiente script de R y sugiere mejoras de eficiencia:",
                               limpiar_comentarios = FALSE,
                               stop_marker = NULL) {
  
  # --- 1. Verificación del archivo ---
  if (!file.exists(file_path)) {
    stop(paste("El archivo no se encontró:", file_path))
  }
  
  # --- 2. Lectura del archivo ---
  lines_to_process <- readLines(file_path)
  
  # --- 3. Lógica del marcador de corte ---
  if (!is.null(stop_marker)) {
    stop_line_index <- which(lines_to_process == stop_marker)
    if (length(stop_line_index) > 0) {
      lines_to_process <- lines_to_process[1:(stop_line_index[1] - 1)]
      message(sprintf("Análisis detenido en el marcador: '%s'", stop_marker))
    } else {
      warning("El marcador de corte especificado no se encontró en el archivo.")
    }
  }
  
  # --- 4. Lógica de limpieza de comentarios ---
  if (limpiar_comentarios) {
    message("Limpiando comentarios del código.")
    lines_to_process <- limpiar_codigo(lines_to_process)
  }
  
  # --- 5. Ensamblaje y envío ---
  codigo_final <- paste(lines_to_process, collapse = "\n")
  prompt_final <- sprintf("%s\n\n```R\n%s\n```", prompt_base, codigo_final)
  
  # Llama al método send del tracker
  return(tracker_obj$send(prompt_final))
}

message("Toolkit de IA cargado correctamente.")
