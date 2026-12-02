# PKLaboratory

PKLaboratory es una aplicación web en R Shiny para explorar cómo cambia la concentración de un fármaco con distintas pautas de administración. Utiliza **mrgsolve** para simular modelos farmacocinéticos y **nlme** para estimar sus parámetros a partir de concentraciones observadas.

[**Abrir PKLaboratory**](https://pklaboratory.shinyapps.io/pklaboratory/) · El acceso requiere una cuenta facilitada por quien administra la aplicación.

## Primera simulación

1. Inicia sesión y abre **Simulación**. La aplicación precarga el modelo `pk1` con una pauta de ejemplo.
2. Pulsa **Simular** para ver la curva y la tabla de resultados.
3. Modifica el número de dosis y el intervalo entre ellas. Vuelve a pulsar **Simular** y observa cómo cambia la curva. Puedes descargar la gráfica en PNG y los resultados completos en CSV.

## Modelos propios y datos observados

- **Crear un modelo.** Escribe su definición en el editor de código o constrúyelo con el asistente por componentes. Puedes guardarlo en tu cuenta y compartirlo con otros usuarios a través del catálogo.
- **Ajustar un modelo.** Carga un CSV con una fila por concentración observada para ajustar cada paciente por separado o estimar parámetros poblacionales mediante un modelo de efectos mixtos.
- **Probar un ajuste con datos de ejemplo.** Descarga `theoph.csv` desde la guía de uso de la aplicación. Selecciona el modelo `pk1`, carga el archivo y elige `EV` como compartimento de la dosis. Pulsa **Continuar con el análisis** y después **Ajustar cada paciente**. Para iniciar el ajuste poblacional con esos resultados, pulsa **Usar la mediana como valores iniciales** y luego **Estimar parámetros**.

## Ejecución local

Necesitas Git, R y las herramientas de compilación de C++ de tu plataforma para compilar modelos con mrgsolve.

1. Clona el repositorio y entra en la carpeta del proyecto desde la terminal.

   ```sh
   git clone https://github.com/isamorro/PKLaboratory.git
   cd PKLaboratory
   ```

2. Abre R en esa carpeta e instala las dependencias.

   ```r
   install.packages(c(
     "shiny", "mrgsolve", "nlme", "bslib", "ggplot2", "htmltools",
     "callr", "jsonlite", "later", "promises", "DBI", "pool",
     "RPostgres", "sodium"
   ))
   ```

3. Configura la conexión a PostgreSQL para iniciar sesión y guardar modelos. Define `PGHOST`, `PGDATABASE`, `PGUSER` y `PGPASSWORD` en el entorno de R. Si utilizas un archivo personal `.Renviron`, reinicia R para cargarlo. `PGSSLMODE` tiene el valor predeterminado `require`.

   En el primer arranque, la aplicación intenta crear las tablas de usuarios y sesiones. El catálogo requiere una tabla `user_models` preexistente, que la aplicación amplía. Para entrar, el administrador debe dar de alta una cuenta en `app_users`. El código de conexión y las operaciones del catálogo se encuentran en [database.R](R/model/database.R) y [user_models.R](R/model/user_models.R).

4. Inicia la aplicación desde la consola de R.

   ```r
   shiny::runApp(".", launch.browser = TRUE)
   ```

## Pruebas

Instala las dependencias de pruebas desde R con `install.packages(c("testthat", "covr", "withr"))`. Después, ejecuta el siguiente comando desde la raíz del repositorio para ver los resultados y la cobertura por archivo y por capa.

```sh
Rscript tests/run_tests.R
```

Para incluir las pruebas de integración con PostgreSQL, configura la conexión a una base de datos de pruebas y define `PKLAB_TEST_DB=true` antes de ejecutar el comando.

## Autoría y licencia

Trabajo Fin de Grado de Isabel Morro Tabares, Universidad de Granada. Distribuido bajo la [Licencia Pública General de GNU, versión 3](LICENSE).
