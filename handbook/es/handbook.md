---
language: Español
ui.home: Inicio
ui.handbook: Manual
ui.title: Manual de Tero Subtitler
ui.search: Buscar en el manual
ui.searchShort: Buscar
ui.onPage: En esta página
ui.chapter: Capítulo
ui.prev: Anterior
ui.next: Siguiente
ui.pager: Capítulo anterior y siguiente
ui.eyebrow: Manual de usuario · versión 1.0.2
ui.start: Empezar a leer
ui.latest: Descargar la última versión
ui.heroAlt: Ventana principal de Tero Subtitler con la lista de subtítulos, la vista previa del vídeo y la línea de tiempo con la forma de onda
ui.gs: Primeros pasos
ui.step: Paso
ui.card1: Instala Tero y deja que el asistente descargue los programas auxiliares.
ui.card2: Conoce la lista de subtítulos, el editor, el vídeo y la línea de tiempo.
ui.card3: Abre, guarda, importa y exporta subtítulos en más de 45 formatos.
ui.browse: Explorar el manual
ui.foot: Escrito para la versión de desarrollo actual de Tero Subtitler (rama main). Las capturas se tomaron en Linux con la interfaz en inglés; Windows y macOS tienen los mismos menús y opciones.
ui.noResults: No hay resultados para
ui.openChapters: Abrir capítulos
ui.chapters: Capítulos
ui.language: Idioma
ui.guide: Guía
ui.guides: Guías paso a paso
ui.guidesIntro: Recetas cortas para las tareas más comunes, con capturas reales.
ui.zoom: Ampliar captura
group.getting-started: Primeros pasos
group.working-with-subtitles: Trabajar con subtítulos
group.video-and-audio: Vídeo y audio
group.translation-and-quality: Traducción y calidad
group.tools-and-reference: Herramientas y referencia
group.guides: Guías
lead: Tero Subtitler es un editor de subtítulos libre y de código abierto para Windows, macOS y Linux. Este manual cubre la versión 1.0.2.x (la rama main actual) y recorre cada menú, ventana y herramienta, desde el primer arranque hasta la entrega del archivo de subtítulos terminado.
---

# Introducción {#introduction}

Tero Subtitler ("Tero", para abreviar) permite crear, sincronizar, traducir, transcribir, revisar y convertir subtítulos. Reproduce el vídeo en un reproductor integrado, dibuja la forma de onda del audio debajo y mantiene cada entrada en una lista que se edita directamente.

Lo que puedes hacer con Tero:

- **Crear y editar** subtítulos en decenas de formatos (SubRip, WebVTT, ASS, TTML, EBU STL, iTunes Timed Text, Netflix Timed Text, DCinema, hoja de cálculo y muchos más).
- **Sincronizarlos** con el vídeo y la forma de onda, fotograma a fotograma, en milisegundos o en código de tiempo SMPTE.
- **Traducir** con el Modo traductor (original y traducción lado a lado), una memoria de traducción, listas de terminología y la traducción automática de Google.
- **Transcribir** el audio automáticamente con Whisper.cpp o Faster-Whisper, o escribirlo tú mismo en el Modo de transcripción.
- **Controlar la calidad** con perfiles del sector (Netflix, Amazon, Disney, BBC y otros), un corrector ortográfico y un corrector automático.
- **Exportar** a Blu-ray SUP, secuencias de imágenes, formatos de texto personalizados, audio (texto a voz), vídeo doblado y vídeo con los subtítulos incrustados.

**Cómo leer este manual.** Los capítulos siguen el orden de un trabajo típico: instalar, abrir un archivo, editar, sincronizar, revisar y guardar. Las rutas de menú se escriben así: **Editar › Tiempos › Desplazar tiempos...**. Los nombres de menús y opciones son los de la interfaz de Tero en español. Los atajos de teclado se muestran para Windows y Linux; en macOS la mayoría de los comandos habituales usan **Cmd** donde ves **Ctrl**. Todos los atajos se pueden cambiar (ver [capítulo 13](#keyboard-shortcuts)).

Las capturas de este manual se tomaron en Linux con el tema claro predeterminado y la interfaz en inglés, y muestran todos los tiempos en modo SMPTE (HH:MM:SS:FF, aquí a 25 fps). Windows y macOS se ven un poco distintos, pero tienen los mismos menús y opciones.

# Instalación y primer arranque {#installation}

Descarga Tero desde la [página de versiones en GitHub](https://github.com/URUWorks/TeroSubtitler/releases), instálalo y deja que el **Asistente de configuración** descargue los programas auxiliares que necesita.

## Instalación {#installing}

| Plataforma | Qué descargar | Notas |
|---|---|---|
| Windows | El instalador (`.exe`) o el `.zip` portable (x64 o ARM64) | El instalador puede descargar por ti las herramientas opcionales. |
| macOS | El instalador `.pkg` o el `.zip` con la aplicación | Mueve Tero a Aplicaciones. Hay una versión aparte para versiones antiguas de macOS. |
| Linux | El archivo `.tar.gz` | Extráelo donde quieras y ejecuta `tero`. Instala `libmpv` desde tu distribución si el asistente indica que falta. |

## Programas auxiliares {#helper-programs}

Tero hace la edición por sí mismo y se apoya en programas externos gratuitos para el trabajo con medios. Solo **libmpv** es imprescindible.

| Componente | Se necesita para | ¿Obligatorio? |
|---|---|---|
| libmpv | Reproducir vídeo y audio dentro de Tero | Sí |
| FFmpeg | Extraer la forma de onda, generar vídeo, extraer pistas | Recomendado |
| yt-dlp | Abrir medios desde una URL (YouTube y otros sitios) | Opcional |
| Whisper.cpp | Transcripción automática (Audio a texto) | Opcional |
| Faster-Whisper | Transcripción automática más rápida, con soporte para GPU NVIDIA | Opcional |
| PySceneDetect | Otro detector de cambios de plano (Tero tiene uno integrado) | Opcional |
| Tesseract | OCR al importar subtítulos de imagen Blu-ray SUP | Opcional |

## El Asistente de configuración {#the-getting-started-wizard}

El asistente se abre la primera vez que ejecutas Tero. Puedes volver a abrirlo en cualquier momento desde **Ayuda › Asistente de configuración...**.

1. **Bienvenida.** Haz clic en **Siguiente**.
2. **Idioma y componentes.** Elige el idioma de la interfaz. Tero comprueba entonces cada programa auxiliar: *Success* significa que lo encontró y *Not located* que no. Haz clic en **Descargar** junto a cualquier componente que quieras y Tero lo instala por ti.
3. **Diseño y modo de código de tiempo.** Elige cómo se muestran los tiempos, **Media \[HH:MM:SS.ZZZ\]** (milisegundos) o **SMPTE \[HH:MM:SS:FF\]** (fotogramas), y un diseño del espacio de trabajo: **Clásico**, **Invertido** o **Vertical**. Ambos se pueden cambiar más tarde.

![El asistente comprueba cada programa auxiliar y ofrece descargar los que faltan.](../images/wizard_components.png)

![Elige el modo de código de tiempo y el diseño del espacio de trabajo.](../images/wizard_layout.png)

## La pantalla de bienvenida {#the-welcome-screen}

Después del asistente, y en cada arranque, Tero muestra la pantalla de bienvenida. Desde aquí puedes empezar un **Nuevo proyecto de subtítulos**, empezar una **Nueva transcripción manual** (abre el Modo de transcripción, ver [capítulo 10](#translation)), **Abrir archivo...**, lanzar una **Conversión por lotes...**, reabrir uno de tus **Archivos recientes** o **Salir**. Desmarca **Mostrar al inicio** para ir directamente a la ventana principal la próxima vez.

![La pantalla de bienvenida.](../images/welcome.png)

## Dónde guarda Tero sus ajustes {#where-tero-keeps-its-settings}

En Windows y Linux, los ajustes se guardan en `tero.cfg` junto al programa, con las carpetas `Shortcuts`, `Dictionaries`, `Languages` y `OCR`. En macOS se guardan en una carpeta `tero` dentro de tu carpeta personal. Borrar `tero.cfg` devuelve Tero a sus valores predeterminados y el asistente vuelve a ejecutarse.

# La ventana principal {#main-window}

La ventana principal tiene cinco zonas: las barras de herramientas arriba, la lista de subtítulos, el editor de entradas debajo de ella, la vista previa del medio a la derecha y la línea de tiempo (forma de onda) abajo. Cada zona se puede mostrar, ocultar o mover.

![La ventana principal en el diseño Clásico: lista de subtítulos (arriba a la izquierda), editor de entradas (abajo a la izquierda), vista previa del medio (derecha) y línea de tiempo con la forma de onda (abajo). Los iconos bajo las entradas 4, 5 y 6 señalan reglas incumplidas.](../images/main.png)

## Barras de herramientas {#toolbars}

La barra principal reúne los botones de archivo (Nuevo, Abrir, Cargar medio, Guardar), Deshacer/Rehacer, Cortar/Copiar/Pegar, los botones de entrada (insertar, borrar), las casillas de **FPS de entrada y de salida** y la casilla **Acción rápida**. Escribe el nombre de cualquier comando en Acción rápida (por ejemplo "desplazar") y elígelo de la lista para ejecutarlo sin abrir un menú. Muestra u oculta cada grupo desde **Ver › Barra de herramientas**. Las listas desplegables de formato y codificación (ocultas por defecto) fijan el formato y la codificación que se usan al guardar.

## La lista de subtítulos {#the-subtitle-list}

Cada fila es una entrada de subtítulo. Las columnas son:

| Columna | Muestra |
|---|---|
| #/Pausa | El número de entrada y, debajo, la pausa respecto a la entrada anterior |
| Tiempos | Tiempo inicial y tiempo final |
| Duración | Cuánto tiempo permanece la entrada en pantalla |
| Estilo/Actor | El estilo ASS o el nombre del actor |
| Texto | El texto del subtítulo, con la cursiva y otras etiquetas dibujadas como formato |
| Traducción | El texto traducido (solo en Modo traductor) |
| CPS / WPM / CPL | Caracteres por segundo, palabras por minuto y caracteres por línea |

Elige las columnas visibles en **Ver › Columnas**. Cuando **Mostrar errores en la lista** está activado (Ajustes › General), unos pequeños iconos bajo el número señalan problemas como una pausa demasiado corta (la pausa se pone en rojo), demasiados caracteres por segundo, una línea demasiado larga o texto para personas con discapacidad auditiva. Las reglas vienen del perfil de convenciones activo ([capítulo 11](#quality-control)).

Haz clic en una fila para seleccionarla. Usa Ctrl+clic o Shift+clic para seleccionar varias. Con el botón derecho se abre un menú contextual con los comandos más habituales.

## El editor de entradas {#the-entry-editor}

El editor muestra la entrada seleccionada. De arriba abajo, a la izquierda, están la casilla del **actor** y cuatro casillas de tiempo: **tiempo inicial**, **tiempo final**, **duración** y **pausa** respecto a la entrada anterior. Usa las flechitas o la rueda del ratón para ajustar un valor.

La barra sobre el cuadro de texto tiene entrada anterior/siguiente, **Negrita**, **Cursiva**, **Subrayado**, **Tachado**, **Color**, **Borrar formato**, la alineación horizontal (izquierda, centro, derecha, ninguna) y la posición vertical (abajo, centro, arriba). Hay más barras del editor (líneas, palabras, entrada) que se activan en **Ver › Barra de herramientas › Editor**.

La etiqueta sobre el cuadro de texto cuenta los caracteres por línea y los CPS, por ejemplo *Text (25/19=44 characters at 16.07 CPS)*. La barra de color bajo el cuadro de texto se va llenando a medida que te acercas al límite de CPS.

## Vista previa del medio y línea de tiempo {#media-preview-and-timeline}

La vista previa reproduce el vídeo con tus subtítulos dibujados encima. Debajo están la posición, la duración total y los FPS, y los controles de reproducción. La línea de tiempo muestra la forma de onda del audio con tus entradas como bloques que puedes arrastrar ([capítulo 7](#media-and-timeline)).

Pulsa **<kbd>F10</kbd>** para desacoplar la ventana del medio y **<kbd>F11</kbd>** para desacoplar la línea de tiempo, por ejemplo para llevar el vídeo a un segundo monitor. **<kbd>Ctrl+Q</kbd>** oculta o muestra la vista previa del medio.

## Modos de vista y diseños {#view-modes-and-layouts}

El menú **Ver** cambia entre las formas de trabajar con tus subtítulos:

- **Modo de lista** (predeterminado): la lista de subtítulos y el editor de entradas.
- **Modo de código fuente**: edita el archivo entero como texto plano en el formato propio de Tero.
- **Modo de transcripción**: un editor de texto libre para escribir una transcripción mientras se reproduce el vídeo ([capítulo 10](#translation)).
- **Modo traductor** (<kbd>Ctrl+T</kbd>): añade una columna Traducción y un segundo cuadro de texto ([capítulo 10](#translation)).

**Ver › Ventanas › Diseños** cambia entre los diseños **Clásico**, **Invertido** (el medio a la izquierda) y **Vertical** (el medio arriba).

![El menú Ver.](../images/menu_view.png)

## Barra de estado {#status-bar}

La barra de estado muestra consejos y mensajes a la izquierda, el idioma del corrector ortográfico (haz clic en él para cambiar de diccionario) y la entrada seleccionada sobre el total, por ejemplo *2 / 8*.

# Archivos y formatos {#files-and-formats}

Abre un subtítulo con **Archivo › Abrir subtítulo...** (<kbd>Ctrl+O</kbd>) o arrastrándolo a la ventana. Tero detecta el formato, la codificación y la velocidad de fotogramas, y abre el vídeo con el mismo nombre si lo encuentra en la misma carpeta.

![El menú Archivo.](../images/menu_file.png)

## Abrir archivos {#opening-files}

- **Abrir subtítulo...** abre cualquier archivo de subtítulos compatible. Si los tiempos de un archivo basado en fotogramas coinciden con una velocidad de fotogramas, Tero ofrece usarla. Activa **Solicitar FPS antes de cargar un archivo** o **Solicitar codificación antes de cargar un archivo** en Ajustes › General si quieres elegirlos cada vez.
- **Abrir traducción...** abre un segundo archivo en la columna Traducción (y activa el Modo traductor).
- **Abrir proyecto...** abre un *proyecto de traducción de subtítulos* (`.stp`), que recuerda juntos el archivo original, el de traducción y el vídeo.
- **Archivos recientes** lista los archivos que abriste últimamente.
- **Restaurar copia de seguridad...** reabre una copia automática. Tero guarda una cada pocos minutos (5 por defecto, se ajusta en Ajustes › General; 0 la desactiva).

## Guardar archivos {#saving-files}

- **Guardar subtítulo** (<kbd>Ctrl+S</kbd>) guarda en el mismo archivo y formato. **Guardar subtítulo como...** permite elegir nombre, formato y codificación nuevos. La extensión se añade sola.
- **Guardar traducción** (<kbd>Ctrl+Shift+S</kbd>) y **Guardar traducción como...** guardan la columna Traducción como un archivo propio.
- **Guardar proyecto...** guarda un proyecto `.stp`.
- Antes de guardar, Tero comprueba los subtítulos contra el formato. Si hay entradas que incumplen sus reglas (por ejemplo una velocidad de fotogramas que el formato no admite, o demasiadas líneas), te avisa; aun así puedes guardar.
- Los formatos que no pueden guardar anotaciones las conservan en un pequeño archivo oculto junto al subtítulo, así tus anotaciones vuelven al reabrirlo.

## Formatos compatibles {#supported-formats}

Tero lee y escribe más de 45 formatos, entre ellos:

| Familia | Formatos |
|---|---|
| Texto habitual | SubRip (.srt), WebVTT, MicroDVD, SubViewer, MPlayer, JACOSub, karaoke LRC, SAMI (.smi) |
| Con estilos | Advanced SubStation Alpha (.ass), Advanced Subtitles |
| XML / emisión | Timed Text (TTML / DFXP), EBU-TT-D, IMSC 1.1 Text, Netflix Timed Text, iTunes Timed Text (.itt), DCinema Interop y SMPTE, EBU STL, PAC (Screen Electronics), Cavena 890, Cheetah CAP, Avid Caption, Spruce STL |
| Subtítulos ocultos (closed captions) | Scenarist SCC (CEA-608), MacCaption MCC (CEA-608 y CEA-708) |
| DVD y autoría | Adobe Encore, DVD Studio Pro, DVD Subtitle, Sonic Scenarist, Inscriber CG, SoftNI |
| Datos | Hoja de cálculo (.xlsx, .ods), CSV, TSV, el formato propio de Tero Subtitler |
| Masterización | XML de metadatos de Dolby Vision (solo los tiempos de los planos, ver [capítulo 12](#more-tools)) |

El formato y la codificación para los archivos nuevos se fijan en Ajustes › General. **Editar › Propiedades de formato...** reúne opciones propias de cada formato, como el código de idioma de TTML e ITT, los campos de cabecera de EBU STL o la fuente y el número de rollo de DCinema.

## Importar {#import}

**Archivo › Importar** trae material externo al proyecto actual:

- **Subtítulos...** fusiona las entradas de otro archivo con la lista actual, en orden de tiempo.
- **Transcripción...** carga una transcripción de texto en el Modo de transcripción.
- **Texto sin formato...** convierte un texto sin tiempos en entradas. Elige crear una entrada por **línea**, por **párrafo** o por **oración** (segmentación inteligente según la convención activa). Marca **Sincronizar con el audio tras la importación** y Tero sincroniza las entradas con la voz del vídeo usando Whisper.
- **Blu-ray SUP...** lee subtítulos Blu-ray basados en imágenes y los convierte a texto con el OCR de Tesseract. Elige el idioma del OCR en el diálogo; Tero puede descargar los datos de idioma que falten.

![Importar texto sin formato muestra las entradas antes de crearlas.](../images/dlg_importplaintext.png)

## Exportar {#export}

**Archivo › Exportar** crea otros tipos de salida:

- **Solo texto...** escribe solo el texto, con o sin formato.
- **Subtítulos marcados...** guarda solo las entradas que marcaste (Editar › Entradas › Marcar entrada).
- **Transcripción...** guarda el texto escrito en el Modo de transcripción.
- **Formato de texto personalizado...** y **Formato de imagen personalizado...** usan un script de plantilla para producir cualquier disposición de texto o un conjunto de imágenes con un archivo índice. Las plantillas listas para usar (por ejemplo DoStudio y Sonic Scenarist HDMV) están en la carpeta `CustomFormat`.
- **Blu-ray SUP / BDN / VobSub...** genera los subtítulos como imágenes con la resolución y la fuente que elijas. En el cuadro de guardar eliges el tipo: un flujo SUP de Blu-ray, BDN XML (un XML con un PNG por entrada, para las herramientas de autoría de Blu-ray) o VobSub (`.idx` y `.sub`, para DVD y MKV).
- **Vídeo con subtítulos incrustados...** graba los subtítulos en un vídeo nuevo con FFmpeg. Eliges la fuente, el tamaño, el color, la caja, la resolución y los códecs de vídeo y audio, y puedes recortar, encuadrar, rotar o desentrelazar.
- **Vídeo con pistas de subtítulos...** agrega los subtítulos a una copia del vídeo como pistas que se pueden activar y desactivar, sin recodificar el vídeo ni el audio. Mira [cómo agregar pistas de subtítulos a un vídeo](#add-subtitle-tracks-to-video).

## Comparar, Estadísticas y Conversión por lotes {#compare-statistics-and-batch-convert}

- **Archivo › Comparar...** muestra dos archivos de subtítulos lado a lado y resalta las diferencias.
- **Archivo › Estadísticas...** informa totales y promedios: número de entradas, palabras y caracteres, líneas más cortas y más largas, duraciones, CPS, WPM y pausas, cada uno con el número de entrada.
- **Herramientas › Conversión por lotes...** (<kbd>Ctrl+M</kbd>) convierte muchos archivos a la vez a otro formato, codificación o velocidad de fotogramas ([capítulo 12](#more-tools)).

# Edición de subtítulos {#editing}

La mayor parte de la edición se hace en el editor de entradas: selecciona una fila, escribe en el cuadro de texto y la lista se actualiza mientras escribes. Los menús **Editar**, **Buscar** y **Selección** tienen todo lo demás.

![El menú Editar.](../images/menu_edit.png)

## Añadir y quitar entradas {#adding-and-removing-entries}

| Tarea | Cómo |
|---|---|
| Insertar una entrada después de la actual | **<kbd>Ins</kbd>**, o Editar › Insertar entrada |
| Insertar una entrada antes de la actual | **<kbd>Shift+Ins</kbd>** |
| Borrar las entradas seleccionadas | **<kbd>Shift+Del</kbd>** (Tero pregunta antes, salvo que desactives la confirmación) |
| Añadir una entrada mientras se reproduce el vídeo | **<kbd>Alt+Enter</kbd>**, o desde la línea de tiempo ([capítulo 7](#media-and-timeline)) |
| Deshacer / Rehacer | **<kbd>Ctrl+Z</kbd>** / **<kbd>Ctrl+Shift+Z</kbd>**, tantos niveles como necesites |

**Editar › Pegado especial** pega desde el portapapeles en las entradas seleccionadas solo los textos, solo las traducciones, los textos como traducciones o solo los tiempos.

## Trabajar con el texto {#working-with-text}

**Editar › Texto** reúne los comandos de texto:

- **Convertir mayúsculas/minúsculas...** (<kbd>Ctrl+Shift+C</kbd>): tipo oración, minúsculas, MAYÚSCULAS, Tipo Título, iNVERTIDO o **Inteligente** (pasa el texto en mayúsculas a normal y respeta los nombres que indiques).
- **Dividir entradas automáticamente** (<kbd>Ctrl+E</kbd>) parte una línea larga en dos o más líneas equilibradas. **Eliminar saltos de línea** (<kbd>Ctrl+Shift+U</kbd>) las une en una sola.
- **Agregar comillas** (<kbd>Alt+Q</kbd>), **Eliminar los guiones iniciales**, **Intercambiar texto** (intercambia texto y traducción, <kbd>Ctrl+Shift+W</kbd>) y **Borrar texto**.
- **Líneas** y **Palabras** mueven una línea o una palabra a la entrada anterior o siguiente, o entre las líneas de la misma entrada. Son útiles cuando una oración está cortada en el lugar equivocado.
- **Derecha-a-izquierda** invierte el texto y corrige la puntuación para árabe, hebreo y otros idiomas que se escriben de derecha a izquierda.
- **Efectos** crea un efecto de destello o de máquina de escribir dividiendo la entrada en pasos.
- **Leer texto desde archivo...** sustituye los textos por los de otro archivo y conserva tus tiempos.

**Editar › Insertar carácter Unicode › Mapa de caracteres...** inserta cualquier símbolo. **Eliminar caracteres de control Unicode** limpia los caracteres invisibles que dejan algunos programas.

## Formato {#formatting}

Selecciona el texto y pulsa **<kbd>Ctrl+B</kbd>**, **<kbd>Ctrl+I</kbd>** o **<kbd>Ctrl+U</kbd>** para negrita, cursiva o subrayado, o usa **Editar › Formato** para tachado, color y borrar etiquetas. Los botones de alineación del editor fijan la alineación horizontal y la posición vertical (arriba, centro, abajo). Tero escribe cada una con la etiqueta adecuada para el formato en que guardes.

En los archivos ASS, la columna **Estilo/Actor** y la casilla del actor permiten asignar un estilo o un actor a cada entrada. **Ver › Mostrar Actor en vista previa** muestra el nombre del actor sobre el vídeo.

## Entradas {#entries}

**Editar › Entradas** trabaja con entradas completas:

- **Combinar entradas** (<kbd>Ctrl+K</kbd>) une todas las entradas seleccionadas en una. **Fusionar con el siguiente** y **Fusionar con anterior** unen dos vecinas.
- **Dividir entrada** (<kbd>Ctrl+Shift+V</kbd>) divide cada entrada seleccionada que supere el límite de caracteres por línea en varias entradas y reparte su tiempo entre ellas.
- **Distribuir entradas uniformemente** reparte las entradas seleccionadas a lo largo de su tiempo total.
- **Ordenar** (<kbd>Ctrl+Y</kbd>) reordena las entradas por tiempo inicial.
- **Marcar entrada** / **Desmarcar entrada** señala las entradas a las que quieres volver. Salta entre entradas marcadas con <kbd>Ctrl+F12</kbd> / <kbd>Ctrl+Shift+F12</kbd>.
- **Saltar a la siguiente/anterior sin texto** y **Saltar a la siguiente/anterior anotación** recorren las entradas vacías y las que tienen anotaciones.

Para añadir una anotación a una entrada, haz clic derecho sobre ella en la lista y elige **Añadir anotación...**. Las anotaciones se guardan con el archivo, o en un pequeño archivo oculto en los formatos que no pueden guardarlas.

## Buscar y reemplazar {#find-and-replace}

- **Buscar...** (<kbd>Ctrl+F</kbd>), **Buscar siguiente** (<kbd>F3</kbd>), **Buscar anterior** (<kbd>Shift+F3</kbd>).
- **Reemplazar...** (<kbd>Ctrl+R</kbd>) busca en el texto, en la traducción o en ambos, en todas las entradas o desde la seleccionada. Opciones: distinguir mayúsculas, palabra completa, conservar mayúsculas al reemplazar y expresiones regulares.
- **Reemplazo múltiple...** (<kbd>Ctrl+Alt+M</kbd>) aplica de una vez una lista de pares buscar/reemplazar. Cada par puede ser una expresión regular.
- **Ir a la entrada...** (<kbd>Ctrl+G</kbd>) e **Ir al tiempo de vídeo...** (<kbd>F6</kbd>) saltan a un número de entrada o a un tiempo del vídeo.

![Buscar y reemplazar.](../images/dlg_findreplace.png)

## Seleccionar {#selecting}

El menú **Selección** tiene **Seleccionar todo** (<kbd>Ctrl+A</kbd>), **Invertir selección** (<kbd>Ctrl+Shift+I</kbd>), **Seleccionar del actual al primero** o **al último**, y **Modificar selección...** (<kbd>Alt+A</kbd>). Modificar selección elige las entradas cuyo texto contiene, empieza o termina con algo, y las añade a la selección actual, la reemplaza o las resta de ella.

# Tiempos y sincronización {#timing}

Puedes ajustar las entradas una a una en el editor o en la línea de tiempo, o corregir un archivo entero de una vez con las herramientas de **Editar › Tiempos**. La mayoría tiene una opción de **alcance**: todas las entradas, las seleccionadas o desde la seleccionada hasta el final.

## Formatos de tiempo y velocidad de fotogramas {#time-formats-and-frame-rates}

- **Modo de código de tiempo** (Ajustes › General) muestra los tiempos como **Media \[HH:MM:SS.ZZZ\]** (milisegundos) o **SMPTE \[HH:MM:SS:FF\]** (fotogramas). SMPTE admite también drop-frame (DF) para 29,97 y 59,94 fps.
- **<kbd>F2</kbd>** pasa las casillas de tiempo a modo tiempo y **<kbd>Ctrl+F2</kbd>** a modo fotogramas.
- Las dos casillas de FPS de la barra de herramientas son los **FPS de entrada** (la velocidad para la que se hizo el archivo) y los **FPS de salida**. Si pones unos FPS de salida distintos, se convierten todos los tiempos, por ejemplo de 25 a 23,976 fps.

## Herramientas de tiempo {#timing-tools}

| Herramienta | Qué hace |
|---|---|
| Ajustar subtítulos... (<kbd>Alt+L</kbd>) | Vuelve a sincronizar un archivo entero a partir de dos puntos. Indica a Tero el tiempo correcto de la primera y la última línea hablada (Simple), o de varias entradas (Avanzado), y estira y desplaza todo lo que hay entre medio. Úsalo cuando un subtítulo se va desfasando. |
| Sincronizar con el audio... | Averigua solo cuánto van adelantadas o atrasadas todas las entradas comparándolas con la voz del vídeo (no se transcribe nada), y también un subtítulo hecho para otra velocidad de fotogramas (25, 24 o 23,976 fps). Muestra el desfase, la velocidad y qué tan seguro está antes de aplicarlo. También está en el menú **Medio**. |
| Desplazar tiempos... (<kbd>Ctrl+Shift+D</kbd>) | Mueve las entradas antes (−) o después (+) según un desfase. Absoluto desplaza exactamente esa cantidad; Relativo toma como referencia la posición actual del vídeo. |
| Establecer retraso... (<kbd>Ctrl+D</kbd>) | Añade o quita un retraso fijo. |
| Duración automática... (<kbd>Ctrl+Shift+R</kbd>) | Calcula cada duración a partir de su texto: milisegundos por carácter, por palabra y por línea. Elige si aplicarla siempre, solo si es más larga o solo si es más corta que la duración actual. |
| Límites de duración... (<kbd>Ctrl+L</kbd>) | Impone una duración mínima y/o máxima. |
| Establecer pausas... | Fija la pausa entre entradas consecutivas, acortando la primera, la segunda, ambas o la que tenga menos CPS. |
| Expandir/reducir tiempo... (<kbd>Ctrl+Shift+Y</kbd>) | Alarga o acorta las duraciones, opcionalmente solo en entradas de más de N caracteres o N ms. |
| Redondear tiempos... (<kbd>Alt+Shift+R</kbd>) | Redondea los tiempos a fotogramas enteros o a un número de milisegundos. |
| Leer tiempos desde archivo... (<kbd>Ctrl+Shift+T</kbd>) | Toma los tiempos de otro archivo de subtítulos y conserva tus textos. |

En el mismo menú hay comandos más pequeños: **Editar tiempo inicial** / **Editar tiempo final** llevan el foco a las casillas de tiempo; **Tiempo final › Añadir un fotograma** (<kbd>Alt+Z</kbd>) y **Restar un fotograma** (<kbd>Alt+X</kbd>) ajustan el tiempo final; **Extender duración** estira una entrada hasta la anterior o la siguiente, aplica la duración automática o fija la pausa predeterminada.

## Sincronizar mientras miras {#timing-while-you-watch}

Con un vídeo cargado puedes sincronizar las entradas en directo:

- **Establecer tiempo inicial** (<kbd>Alt+C</kbd>) y **Establecer tiempo final** (<kbd>Alt+V</kbd>) copian la posición actual del vídeo en la entrada seleccionada.
- **Iniciar entrada** (<kbd>Num 0</kbd>) y **Fin de entrada** (<kbd>Num .</kbd>) crean entradas sobre la marcha: pulsa una vez cuando empieza una línea y otra cuando termina.
- **Mover entrada** (<kbd>Alt+M</kbd>) lleva la entrada seleccionada a la posición actual sin cambiar su duración.

## Desplazamiento de vídeo {#video-offset}

Si el vídeo tiene metraje extra al principio (por ejemplo una cuenta atrás o barras), usa **Medio › Desplazamiento de vídeo...** para indicarle a Tero la diferencia. Tero muestra y reproduce entonces los subtítulos en su sitio sin cambiar sus tiempos.

# Reproductor y línea de tiempo {#media-and-timeline}

Tero reproduce vídeo y audio con el reproductor mpv integrado y dibuja la forma de onda del audio en la línea de tiempo, así puedes ver dónde se dice cada línea y arrastrar tus entradas a su sitio.

![El menú Medio.](../images/menu_media.png)

## Abrir medios {#opening-media}

- **Medio › Cargar medio...** (<kbd>Ctrl+P</kbd>) abre un archivo de vídeo o de audio. Tero también lo abre solo cuando tiene el mismo nombre que tu subtítulo.
- **Cargar medio desde URL...** reproduce un vídeo de YouTube y de muchos otros sitios mediante yt-dlp. Algunas herramientas (forma de onda, cambios de plano, audio a texto) no están disponibles para medios en línea.
- **Información...** muestra el nombre del archivo, la duración, la velocidad de fotogramas, la resolución y el número de pistas. **Cerrar medio** (<kbd>Ctrl+Shift+P</kbd>) lo descarga.

## Reproducción {#playback}

| Acción | Atajo |
|---|---|
| Reproducir / Pausa | <kbd>Ctrl+Space</kbd> |
| Reproducir la entrada seleccionada | <kbd>Alt+Space</kbd> |
| Detener | <kbd>Ctrl+Backspace</kbd> |
| Retroceder / Avanzar (5 segundos por defecto) | <kbd>Alt+Left</kbd> / <kbd>Alt+Right</kbd> |
| Fotograma anterior / siguiente | <kbd>Num 4</kbd> / <kbd>Num 6</kbd> |
| Atrás / adelante 1 segundo | <kbd>Num 7</kbd> / <kbd>Num 9</kbd> |
| Atrás / adelante 1 minuto | <kbd>Num 1</kbd> / <kbd>Num 3</kbd> |
| Subir / bajar volumen | <kbd>Ctrl+Up</kbd> / <kbd>Ctrl+Down</kbd> |
| Subtítulos más grandes / más pequeños sobre el vídeo | <kbd>Ctrl+Num +</kbd> / <kbd>Ctrl+Num −</kbd> |

Los botones bajo el vídeo permiten además cambiar la **velocidad de reproducción** y activar **Actualizar lista en vista previa**, que sigue en la lista la entrada que se está reproduciendo. **Reproducir selección** en la línea de tiempo puede repetir un fragmento varias veces (fija el número de repeticiones desde su flecha desplegable).

## Opciones de imagen y sonido {#picture-and-sound-options}

- **Relación de aspecto**: Predeterminada, 4:3, 1.66:1, 16:9, 1.75:1, 1.85:1, 2.35:1, 2.39:1, **Recorte automático** (quita las barras negras detectadas en el fotograma actual) y **Barrido panorámico**.
- **Pista de audio**: elige la pista de audio cuando el vídeo tiene varias.
- **Canal de audio**: Ambos canales, Solo el canal izquierdo o Solo el canal derecho. Con uno de los lados, se oye por los dos altavoces: útil cuando una pista estéreo tiene un idioma distinto (o los diálogos y la música) en cada lado. También está en el menú del vídeo.
- **Filtros de audio**: realce de diálogos, normalizador de voz y envolvente, útiles para oír diálogos bajos.
- **Filtros de vídeo**: desenfoque, desentrelazado, realce de bordes, relieve, volteo horizontal/vertical, negativo, enfoque y vintage.
- **Guardar captura de vídeo** guarda el fotograma actual como PNG.
- **Vista previa web...** crea una pequeña página web con el vídeo y tus subtítulos y la abre en tu navegador, para que los compruebes en un reproductor web real.

## La línea de tiempo {#the-timeline}

La línea de tiempo muestra la forma de onda del audio, una regla de tiempo, tus entradas como bloques azules y, si están activados, los cambios de plano como líneas verticales. Si **Extraer la forma de onda automáticamente al cargar un vídeo** está activado (Ajustes › Reproductor), aparece en cuanto abres un vídeo. Si no, usa **Medio › Extraer forma de onda...** y elige la pista de audio. Para esto hace falta FFmpeg.

Muestra u oculta la línea de tiempo con **Ver › Línea de tiempo**. Su barra de herramientas tiene botones de reproducir selección, entradas, zoom y cambios de plano.

**Acciones del ratón en la línea de tiempo**

| Para | Haz esto |
|---|---|
| Desplazarte a izquierda/derecha | Rueda del ratón |
| Acercar/alejar | Shift+rueda, o los botones de zoom |
| Hacer la forma de onda más alta/baja | Ctrl+rueda |
| Llevar el vídeo a un punto | Doble clic en la forma de onda, o clic en la regla de tiempo |
| Seleccionar un rango | Arrastra sobre un espacio vacío |
| Crear una entrada a partir del rango | Clic derecho › Añadir entrada, o <kbd>Alt+Enter</kbd> |
| Cambiar el inicio o el final de una entrada | Arrastra su borde izquierdo o derecho |
| Mover una entrada | Arrastra su parte central (todas las seleccionadas se mueven juntas) |
| Extender la entrada seleccionada hasta un punto | Shift+clic |
| Añadir o quitar una entrada de la selección | Ctrl+clic (Cmd+clic en macOS) |
| Evitar el ajuste a cambios de plano y entradas | Mantén Ctrl mientras arrastras |
| Permitir que se solape con la vecina | Mantén Alt mientras arrastras |

Cuando **Mostrar el fotograma al arrastrar un borde de entrada en la línea de tiempo** está activado, el vídeo muestra el fotograma exacto bajo el borde mientras arrastras.

El menú del clic derecho tiene además **Reproducir selección**, **Reproducir desde / antes / después de la selección**, **Borrar entrada**, **Dividir entrada en la posición del cursor**, **Zoom a la selección**, los comandos de cambios de plano ([capítulo 8](#shot-changes)), **Centrar forma de onda** y **Detectar zonas de silencio** (lista las partes en silencio para que saltes a ellas).

## Detectar segmentos de diálogo {#detect-dialog-segments}

**Medio › Detectar segmentos de diálogo...** crea entradas vacías allí donde el audio tiene voz, usando el umbral de volumen fijado en Ajustes › General. Reemplaza todas las entradas existentes, así que úsalo en un proyecto nuevo. Después puedes escribir o transcribir el texto.

# Cambios de plano {#shot-changes}

Los cambios de plano son los cortes del vídeo. Las guías profesionales piden que los subtítulos empiecen y terminen a unos fotogramas de un corte, y Tero puede detectar los cortes, mostrarlos en la línea de tiempo y ajustar tus entradas a ellos.

![La ventana Cambios de plano.](../images/dlg_shotchanges.png)

## Detectar, importar y exportar {#detecting-importing-and-exporting}

Abre **Medio › Cambios de plano...** con un vídeo cargado.

1. **Detectar.** Elige la **Aplicación para detección**: **Tero (integrado)**, **FFmpeg** o **PySceneDetect** (si está instalado y configurado en Ajustes › Herramientas). Ajusta la **Sensibilidad de detección** (un valor más bajo encuentra más cortes) y haz clic en **Detectar**. Los tiempos aparecen en la lista, como HH:MM:SS:FF en modo SMPTE o en milisegundos en modo Media.

    - **Tero (integrado)** es la opción predeterminada y no necesita ningún programa extra. Encuentra los cortes secos con precisión de fotograma, y también los fundidos y las disolvencias, sin confundirlos con destellos ni movimientos de cámara.
    - Con el detector integrado puedes cambiar la **Sensibilidad de detección** después de detectar: la lista se actualiza al instante, sin volver a analizar el vídeo.
    - Si el **Recorte automático** está activado en el reproductor (Medio › Relación de aspecto), solo se analiza la imagen dentro de las barras negras.

2. **Importar...** carga cortes de otro programa. Elige el **Código de tiempo al importar** que corresponda al archivo: fotogramas, segundos, milisegundos, HH:MM:SS.ZZZ, HH:MM:SS:FF, una EDL (lista de decisiones de edición) o XML.

3. **Exportar...** guarda la lista para otro programa, en el **Código de tiempo al exportar** que elijas.

4. **Desplazamiento** suma o resta un tiempo fijo a cada corte, para cuando el original empezaba en otro código de tiempo.

5. Haz clic en **Aplicar** para cargar los cortes en la línea de tiempo. Tero los recuerda y los vuelve a cargar la próxima vez que abras el mismo vídeo.

## Trabajar con los cambios de plano {#working-with-shot-changes}

Muestra u oculta las líneas con **Ver › Cambios de plano**. Desde el menú del clic derecho de la línea de tiempo o su barra de herramientas puedes **Insertar cambio de plano** en el cursor, **Borrar cambio(s) de plano** y **Saltar al cambio de plano anterior / siguiente**. **Mostrar miniaturas** añade una pequeña imagen de cada plano en la línea de tiempo, y **Regenerar miniaturas** las vuelve a dibujar.

**Mostrar espectrograma** (en **Ver** y en el menú del clic derecho de la línea de tiempo) dibuja el espectrograma del audio debajo de la forma de onda: el tiempo de izquierda a derecha, las frecuencias graves abajo y las agudas (hasta 11 kHz) arriba, más brillantes cuanto más fuertes. Ayuda a ver dónde empieza y termina la voz sobre música o ruido. La forma de onda queda encima, translúcida. El espectrograma se hace al extraer el audio y se guarda con la forma de onda (también en los proyectos); una forma de onda extraída con una versión anterior no lo tiene: vuelve a extraer el audio para verlo.

Mientras arrastras entradas en la línea de tiempo, sus bordes se ajustan a los cambios de plano cercanos (mantén Ctrl para evitarlo). Para corregir muchas entradas de una vez, ejecuta **Herramientas › Corregir subtítulos...** con las opciones **Ajustar tiempos a cambios de plano**, **Ajustar entrada a cambio de plano**, **Ajustar salida a cambio de plano**, **Ajustar entrada lejos del cambio de plano** y **Encadenamiento de entradas**. Cuánto cuenta como "cerca" y cuántos fotogramas dejar respecto a un corte se fija en el perfil de convenciones (Ajustes › Convenciones): *ajuste / umbral de cambio de plano*, *entradas después del cambio de plano*, *salidas antes del cambio de plano* y *encadenamiento*.

# Audio a texto (transcripción automática) {#audio-to-text}

**Medio › Audio a texto...** escucha el audio del vídeo y escribe por ti subtítulos con tiempos, usando el reconocimiento de voz Whisper de OpenAI. Funciona en tu propia computadora: no se sube nada.

![La ventana Audio a texto.](../images/dlg_audiototext.png)

## Antes de empezar {#before-you-start}

1. Carga el vídeo (o el archivo de audio).
2. Asegúrate de tener un motor instalado. Descarga **Whisper.cpp** o **Faster-Whisper** desde el Asistente de configuración, o indica sus rutas en Ajustes › Herramientas.
3. Descarga un modelo: haz clic en **...** junto a **Modelo**, elige uno y haz clic en **Descargar**.

| Motor | Ideal para |
|---|---|
| Whisper.cpp | Cualquier computadora. Funciona con el procesador; buena velocidad con los modelos pequeños o cuantizados (q5, q8). |
| Faster-Whisper | Resultados más rápidos y tarjetas gráficas NVIDIA. La primera vez, Tero ofrece descargar las bibliotecas de NVIDIA (unos 1,3 GB); sin ellas usa el procesador. |

Los modelos van de **tiny** (unos 75 MB, el más rápido y el menos preciso), pasando por **base**, **small** y **medium**, hasta **large-v3** y **large-v3-turbo** (la mejor precisión, de 1,5 a 3 GB). Los modelos terminados en **.en** son solo para inglés y algo más precisos en ese idioma. Empieza con *small* o *large-v3-turbo* y sube si el resultado tiene demasiados errores.

## Opciones {#options}

- **Pista**: la pista de audio que se transcribe.
- **Idioma**: el idioma hablado, o **Detección automática**.
- **Agregar subtítulos mientras se transcribe**: las entradas aparecen en la lista a medida que se reconocen. **Cargar subtítulos después de la transcripción**: la lista se llena al final.
- **Traducir al inglés**: Whisper traduce la voz al inglés en lugar de transcribirla.
- **Idiomas mezclados (detectar cada parte)**: para audio que cambia de idioma. Disponible con Faster-Whisper cuando el idioma es Detección automática.
- **Longitud máxima de línea** y **Número máximo de líneas**: dividen el resultado para que respete tus límites.
- **Sincronizar los textos actuales (solo los tiempos)**: conserva los textos que ya tienes y solo toma los tiempos del audio. Úsalo para sincronizar un guion que ya tienes.
- **Segmentación inteligente**: reconstruye las entradas siguiendo las reglas de CPS, CPL y duración del perfil de convenciones activo, en lugar de usar los segmentos propios de Whisper.
- **Incluir sonidos (\[Music\], \[Applause\]...)**: conserva las descripciones de sonidos en el resultado.
- **Identifica a los hablantes en Actor (número, 0 = automático)**: Tero reconoce quién habla y escribe *Actor 1*, *Actor 2*, etc. en el Actor de cada entrada. Indica el número de hablantes si lo sabes, o deja 0 para que lo detecte solo. Funciona solo con Faster-Whisper, junto con **Cargar subtítulos después de la transcripción** o **Segmentación inteligente**, y no con *Sincronizar los textos actuales*. Los hablantes se añaden a la lista de actores del editor, así puedes elegirlos para otras entradas.

Haz clic en **Generar**. Una barra de progreso muestra el trabajo; los archivos largos tardan, sobre todo con modelos grandes en el procesador. Cuando termine, revisa el texto y los tiempos: la transcripción automática es un primer borrador, no un subtítulo terminado.

**Consejo.** Para sincronizar una transcripción que ya tienes sin usar Audio a texto, usa **Archivo › Importar › Texto sin formato...** con *Sincronizar con el audio tras la importación* ([capítulo 4](#files-and-formats)).

# Traducción y transcripción {#translation}

Tero tiene un modo dedicado para cada una: el **Modo traductor** pone el original y la traducción lado a lado, y el **Modo de transcripción** te da un editor de texto sencillo para escribir lo que oyes.

## Modo traductor {#translator-mode}

Pulsa **<kbd>Ctrl+T</kbd>** (Ver › Modo traductor). La lista gana una columna **Traducción** y el editor muestra dos cuadros de texto: el texto original a la izquierda y tu traducción a la derecha, cada uno con su propio recuento de caracteres y CPS. Los tiempos son comunes a ambos.

![El Modo traductor añade la columna Traducción y un segundo cuadro de texto.](../images/translator_mode.png)

Un flujo de trabajo típico:

1. Abre el subtítulo original con **Archivo › Abrir subtítulo...**.
2. Activa el Modo traductor y escribe la traducción entrada a entrada. Para partir de un archivo de traducción existente, usa **Archivo › Abrir traducción...**.
3. Guarda la traducción como un archivo propio con **Archivo › Guardar traducción como...**, o guarda ambos juntos con **Archivo › Guardar proyecto...** (`.stp`).

Las herramientas de búsqueda, reemplazo, ortografía, corrección y calidad permiten elegir la **Fuente**: Texto, Traducción o ambos.

## Traducción automática {#auto-translate}

**Herramientas › Traducción automática...** (<kbd>Ctrl+Shift+G</kbd>) traduce con Google Translate. Elige los idiomas de **origen** y de **traducción**, la columna de **entrada** (texto o traducción) y la de **salida**, y el alcance (todas, las seleccionadas o desde la seleccionada). Se necesita conexión a Internet. Revisa siempre la traducción automática.

![Traducción automática.](../images/dlg_translate.png)

## Memoria de traducción {#translation-memory}

Una memoria de traducción (TM) guarda pares de oraciones originales y traducidas en un archivo `.tmx` estándar, para que reutilices el trabajo anterior.

1. **Herramientas › Memoria de traducción › Ajustes...**: crea o abre un archivo `.tmx` y fija sus idiomas de origen y de traducción.
2. **Mostrar...** (<kbd>F9</kbd>) abre la ventana de la TM. Mientras recorres las entradas, lista las oraciones parecidas de la memoria con un porcentaje de coincidencia.
3. Pulsa **<kbd>Ctrl+1</kbd>**, **<kbd>Ctrl+2</kbd>** o **<kbd>Ctrl+3</kbd>** para usar la primera, segunda o tercera sugerencia, o haz clic en **Usar**. Pulsa **<kbd>Ctrl+Enter</kbd>** para validar la traducción actual y añadirla a la memoria.
4. **Añadir líneas traducidas a la memoria** añade de una vez todas las entradas traducidas. **Listado...** muestra la memoria completa; **Guardar una copia...** la exporta; **Abrir carpeta de memorias de traducción** muestra dónde están los archivos.

## Terminología {#terminology}

**Herramientas › Terminología** funciona como la TM, pero para términos sueltos (un glosario en formato `.tbx`). Fija el archivo y los idiomas en **Ajustes...**, añade términos con **Agregar...** y abre **Mostrar...** para ver los términos encontrados en la entrada actual con sus traducciones aprobadas.

## Modo de transcripción {#transcription-mode}

Elige **Ver › Modo de transcripción**, o **Nueva transcripción manual** en la pantalla de bienvenida. La lista se sustituye por un editor de texto libre, mientras el vídeo y la línea de tiempo siguen disponibles.

- Reproduce el vídeo y escribe lo que oyes.
- Pulsa **<kbd>Ctrl+J</kbd>** para insertar el tiempo actual del vídeo, por ejemplo *(00:01:23:10)* en modo SMPTE, o *(00:01:23.400)* en modo Media. Haz clic en un tiempo del texto para llevar el vídeo a ese punto.
- Guarda tu trabajo con **Archivo › Exportar › Transcripción...** y reábrelo con **Archivo › Importar › Transcripción...**.
- Cuando la transcripción esté lista, usa **Archivo › Importar › Texto sin formato...** con *Sincronizar con el audio* para convertirla en subtítulos con tiempos.

Salir del Modo de transcripción con texto sin guardar pide confirmación, porque el texto se perdería.

# Control de calidad {#quality-control}

Tero revisa tus subtítulos según un **perfil de convenciones**: un conjunto de reglas de velocidad de lectura, longitud de línea, duraciones y pausas. Elige el perfil que corresponda a tu cliente y usa Corregir subtítulos, Control de calidad y Corrector ortográfico antes de entregar.

## Perfiles de convenciones {#convention-profiles}

Elige el perfil activo en **Ajustes › Convenciones › Perfil**. Tero incluye perfiles para Netflix (varios idiomas, adultos e infantil), Amazon Prime Video, Disney, BBC, Channel 4, ARD/ORF/SRF/ZDF, DCMP, TED y TikTok/YouTube Shorts. Haz clic en **...** junto a la lista para crear uno propio o modificar uno.

| Regla | Ejemplo (Netflix inglés, adultos) |
|---|---|
| Caracteres por segundo (CPS) | 20 |
| Palabras por minuto (WPM) | 240 |
| Caracteres por línea (CPL) | 42 |
| Número máximo de líneas | 2 |
| Duración mínima / máxima | 833 ms / 7000 ms |
| Pausa mínima | 2 fotogramas |
| Ajuste a cambios de plano, distancia de entrada/salida, encadenamiento | en fotogramas (ver [capítulo 8](#shot-changes)) |
| Caracteres repetibles y prohibidos | p. ej. @, http, www, # |

La lista marca cada entrada que incumple una regla (Ajustes › General › **Mostrar errores en la lista**), y la barra de CPS del editor te avisa mientras escribes.

## Corregir subtítulos {#fix-subtitles}

**Herramientas › Corregir subtítulos...** (<kbd>Ctrl+Shift+F</kbd>) encuentra problemas comunes y muestra, para cada uno, la entrada, la acción, el texto o tiempo actual y el resultado tras corregirlo. El panel izquierdo lista cada comprobación con el número de problemas encontrados. Desmarca las comprobaciones o las filas que no quieras y haz clic en **Aplicar**.

![Corregir subtítulos: comprobaciones a la izquierda, cambios propuestos a la derecha.](../images/dlg_fixsubtitles.png)

Las comprobaciones incluyen: espacios y puntos innecesarios, etiquetas no válidas, duraciones demasiado cortas o largas, tiempos solapados, valores de tiempo incorrectos, líneas cortas que se pueden unir, líneas demasiado largas que hay que partir, entradas vacías, puntos suspensivos al carácter único …, caracteres prohibidos, texto para personas con discapacidad auditiva, entradas y caracteres repetidos, líneas con guion incompletas, espaciado de guiones, espacios dentro de corchetes, orden de signos de interrogación y exclamación, errores comunes de OCR, ajuste a cambios de plano, encadenamiento, limpieza de etiquetas, comillas rectas y tipográficas, y corchetes invertidos o desparejados. Elige la **Convención**, la **Fuente** (texto o traducción) y el idioma del **Guión OCR** en la parte inferior.

## Control de calidad {#quality-check}

**Herramientas › Control de calidad...** (<kbd>F8</kbd>) lista cada entrada que incumple una regla del perfil: CPS, WPM, CPL, máximo de líneas, duración mínima y máxima, pausa mínima y problemas de corchetes. Haz doble clic en una fila para ir a la entrada. A diferencia de Corregir subtítulos, no cambia nada, así que úsalo como informe final.

![Control de calidad.](../images/dlg_qualitycheck.png)

## Corrector ortográfico {#spell-check}

**Herramientas › Corrector ortográfico...** (<kbd>F7</kbd>) recorre el texto palabra por palabra. Para cada palabra desconocida ofrece **Sugerencias**; elige **Cambiar** o **Cambiar todo** para corregirla, **Saltar** o **Saltar todo** para dejarla, o **Agregar** para añadirla a tu diccionario.

![Corrector ortográfico.](../images/dlg_spellcheck.png)

Elige el idioma en la casilla **Diccionario**, o haz clic en el idioma de la barra de estado. Tero incluye diccionarios Hunspell para inglés (EE. UU. y Reino Unido), español, portugués (Brasil y Portugal), italiano, búlgaro, coreano, ruso y otros; para añadir otro idioma, copia sus archivos Hunspell `.aff` y `.dic` en la carpeta `Dictionaries`. Pulsa **<kbd>F4</kbd>** (Referencia web) para buscar la palabra bajo el cursor en el sitio web configurado en Ajustes › General.

## Revisar con IA {#review-with-ai}

**Herramientas › Revisar con IA...** le pide a un modelo de lenguaje que corrija la ortografía, la gramática y la puntuación de las entradas. Usa los mismos motores que la [traducción automática](#auto-translate) (OpenAI, Ollama u otro servidor compatible con OpenAI), con el mismo servidor, modelo y clave. Elige el **Idioma** de los subtítulos (o Detección automática), qué **Revisar** (el texto o, en modo traductor, la traducción) y el alcance, y haz clic en **Revisar**. Las entradas van en grupos de 20, así el modelo ve el contexto del diálogo, y se le pide que corrija solo errores: que no reescriba, no acorte ni cambie el estilo, y que mantenga las etiquetas y los saltos de línea.

Nada cambia hasta que haces clic en **Aplicar**. Cada cambio sugerido aparece con el texto **Antes** y **Después**, con las palabras que cambian marcadas en color. Desmarca los que no quieras (con el botón derecho los marcas o desmarcas todos) y elige una fila para ver los dos textos completos debajo de la lista: el texto de después se puede editar, y lo que escribas es lo que se aplica. Todos los cambios aplicados se deshacen juntos con Deshacer.

# Más herramientas {#more-tools}

Los menús **Herramientas** y **Medio** también reúnen herramientas para trabajo por lotes, archivos de medios, voz y metadatos de Dolby Vision.

![El menú Herramientas.](../images/menu_tools.png)

## Conversión por lotes {#batch-convert}

**Herramientas › Conversión por lotes...** (<kbd>Ctrl+M</kbd>) convierte muchos archivos de subtítulos de una vez. Añade archivos con **Agregar...** o una carpeta entera con **Escanear...**, y elige la **Carpeta** de salida, el **Formato**, la **Codificación**, y los **FPS de entrada** y la **Salida FPS** si además quieres cambiar la velocidad de fotogramas. Haz clic en **Aplicar**; la columna Estado muestra el resultado de cada archivo.

![Conversión por lotes.](../images/dlg_batchconvert.png)

## Extractor de pistas {#stream-extractor}

**Herramientas › Extractor de pistas...** lista las pistas de un archivo de vídeo (ID, tipo, idioma, formato) y guarda las pistas de subtítulos o de audio que selecciones en una carpeta de salida. Úsalo para sacar los subtítulos incrustados de un MKV o MP4. Requiere FFmpeg.

## Texto a voz y doblaje {#text-to-speech-and-dubbing}

Las dos herramientas usan el servicio de voz de ElevenLabs. Introduce primero tu **Clave API de ElevenLabs** en Ajustes › Herramientas; el uso se descuenta de tu cuota de ElevenLabs.

- **Herramientas › Texto a voz...** convierte cada entrada en un archivo de audio en la carpeta que elijas. Elige la **Voz**, ajusta **Estabilidad**, **Similitud**, **Exageración de estilo** y **Refuerzo de voz**, y haz clic en **Prueba** para escuchar antes.
- **Medio › Doblaje...** crea una versión doblada del vídeo: genera una voz para cada entrada y la mezcla con el vídeo, opcionalmente sobre una **Música de fondo** al volumen que elijas. Usa una **Voz global** para todo, o desmárcala para elegir una voz por entrada. **Pista de subtítulos** añade además tus subtítulos como una pista en el vídeo nuevo.

## Herramientas de vídeo {#video-tools}

- **Medio › Generar vídeo en blanco...** crea un vídeo provisional de cualquier resolución, FPS y duración, con un color sólido, una imagen, barras de color SMPTE, un código de tiempo incrustado y un tono de prueba de 1 kHz. Es útil cuando tienes que sincronizar subtítulos sin la imagen definitiva.
- **Archivo › Exportar › Vídeo con subtítulos incrustados...** graba los subtítulos en la imagen ([capítulo 4](#files-and-formats)).
- **Archivo › Exportar › Vídeo con pistas de subtítulos...** mete los subtítulos dentro de un MKV, MP4 o MOV como pistas, sin recodificar ([guía](#add-subtitle-tracks-to-video)).

## Metadatos de Dolby Vision {#dolby-vision-metadata}

Cuando una película se vuelve a editar o se conforma, sus metadatos de Dolby Vision (el XML `DolbyLabsMDF` que acompaña al ProRes etalonado) tienen que seguir el nuevo montaje. Tero abre ese XML, muestra cada plano en la línea de tiempo sobre el vídeo y permite recortar, alargar o mover los planos fotograma a fotograma.

1. **Abre el XML** con **Archivo › Abrir subtítulo...**; Tero lo reconoce solo. Cada plano pasa a ser una entrada llamada *Shot 1*, *Shot 2*, etc., con *\[N dynamic frames\]* cuando tiene metadatos por fotograma (fundidos y disolvencias) y *\[source\]* cuando tiene punto de entrada de origen. La velocidad de fotogramas se toma del XML, así que Tero no la pregunta.
2. **Carga el vídeo** (el ProRes nuevo) como siempre. Por defecto, el primer fotograma del vídeo es el primer plano del XML.
3. **Abre Medio › Metadatos de Dolby Vision...** La ventana puede quedar abierta mientras reproduces el vídeo y trabajas en la línea de tiempo.
4. **Guarda** con **Archivo › Guardar subtítulo** (<kbd>Ctrl+S</kbd>). El archivo sigue siendo un XML de Dolby Vision.

![La ventana Metadatos de Dolby Vision: dónde cae un fotograma y un corte que está a un fotograma del cambio de plano del vídeo.](../images/dlg_dolbyvision.png)

**Eliminar o insertar fotogramas.** Elige **Eliminar fotogramas** o **Insertar fotogramas**. En **En**, escribe un código de tiempo de grabación (por ejemplo `01:21:51:21`) o un número de fotograma, o haz clic en **Posición del vídeo** para usar el fotograma que estás viendo. Tero te indica dónde cae ese fotograma, por ejemplo *el fotograma 61 de 136 de "Shot 2"*. Indica el **Número de fotogramas** y haz clic en **Aplicar**. El plano que contiene esos fotogramas se acorta o se alarga, y todos los planos siguientes se corren con él. Los fotogramas insertados justo en un corte van al principio del plano que empieza ahí; marca **En un corte, añade los fotogramas insertados al final del plano anterior** para sumarlos al plano anterior.

**Comprobar los cortes.** Primero detecta los cambios de plano del vídeo (**Medio › Cambios de plano...**, ver [capítulo 8](#shot-changes)). Después ajusta **Buscar hasta (fotogramas)** y haz clic en **Controlar**. Tero lista cada corte del XML que está a unos fotogramas de un cambio de plano (con la diferencia en fotogramas), cada corte sin un cambio de plano cerca y cada cambio de plano sin corte. Haz doble clic en una línea para ir a ese fotograma, y haz clic en **Desplaza el corte al cambio de plano** para corregirlo.

**Primer fotograma del vídeo.** Si el vídeo no empieza en el primer plano, escribe el código de tiempo de grabación de su primer fotograma y haz clic en **Colocar**. Solo cambia cómo se alinean las entradas con el vídeo; los códigos de tiempo del XML no cambian. Además borra el historial de deshacer.

**Qué se guarda.** Tero escribe el XML tal como lo leyó y solo cambia los tiempos: el punto de entrada y la duración de cada plano, el punto de entrada de origen cuando cambió la cabeza de un plano, y los metadatos por fotograma, para que cada fotograma conserve sus propios valores (un fotograma insertado copia los del anterior). Un plano al que se le borraron todos los fotogramas se quita. Si al guardar hay huecos o solapamientos entre planos, Tero te avisa y selecciona el primer problema.

Todo se puede deshacer, y también puedes editar los planos como siempre: arrastrar un corte en la línea de tiempo, desplazar tiempos o dividir un plano. Para quitar un fotograma del medio de un plano, usa la ventana, no la línea de tiempo. La lista puede mostrar avisos de reglas (pausas cortas, CPS) porque los planos no son subtítulos; puedes ignorarlos. Solo un XML de Dolby Vision abierto en Tero se puede guardar en este formato.

## Menú Ayuda {#help-menu}

- **Buscar actualizaciones...** te dice si hay una versión más nueva de Tero y ofrece mostrar la lista de cambios.
- **Asistente de configuración...** vuelve a abrir el asistente, por ejemplo para descargar un componente que omitiste.
- **Ayuda** (<kbd>F1</kbd>) abre la ayuda en línea, y **Acerca de...** muestra la versión y los detalles de compilación.

# Atajos de teclado {#keyboard-shortcuts}

Cada comando puede tener un atajo. La tabla lista los predeterminados del ajuste integrado **Tero** en Windows y Linux. macOS tiene su propio ajuste, que usa Cmd para los comandos habituales (<kbd>Cmd+N</kbd>, <kbd>Cmd+O</kbd>, <kbd>Cmd+S</kbd>, <kbd>Cmd+Z</kbd>, etc.); consulta Ajustes › Atajos para la lista completa. Las teclas marcadas *Num* están en el teclado numérico.

| Área | Comando | Atajo |
|---|---|---|
| Archivo | Nuevo proyecto / Abrir subtítulo / Guardar subtítulo | <kbd>Ctrl+N</kbd> / <kbd>Ctrl+O</kbd> / <kbd>Ctrl+S</kbd> |
| Archivo | Guardar subtítulo como... / Guardar traducción | <kbd>Alt+Shift+O</kbd> / <kbd>Ctrl+Shift+S</kbd> |
| Archivo | Cerrar subtítulos | <kbd>Ctrl+W</kbd> |
| Editar | Deshacer / Rehacer | <kbd>Ctrl+Z</kbd> / <kbd>Ctrl+Shift+Z</kbd> |
| Editar | Insertar entrada después / antes | <kbd>Ins</kbd> / <kbd>Shift+Ins</kbd> |
| Editar | Eliminar entradas | <kbd>Shift+Del</kbd> |
| Editar | Combinar entradas / Dividir entrada | <kbd>Ctrl+K</kbd> / <kbd>Ctrl+Shift+V</kbd> |
| Editar | Ajustes... | <kbd>Alt+S</kbd> |
| Texto | Negrita / Cursiva / Subrayado | <kbd>Ctrl+B</kbd> / <kbd>Ctrl+I</kbd> / <kbd>Ctrl+U</kbd> |
| Texto | Dividir automáticamente / Eliminar saltos de línea | <kbd>Ctrl+E</kbd> / <kbd>Ctrl+Shift+U</kbd> |
| Texto | Convertir mayúsculas/minúsculas... | <kbd>Ctrl+Shift+C</kbd> |
| Texto | Intercambiar texto y traducción | <kbd>Ctrl+Shift+W</kbd> |
| Entradas | Entrada anterior / siguiente | <kbd>Num 2</kbd> / <kbd>Num 8</kbd> |
| Entradas | Marcar / Desmarcar entrada | <kbd>Ctrl+Shift+M</kbd> / <kbd>Ctrl+Shift+A</kbd> |
| Buscar | Buscar / Buscar siguiente / Buscar anterior | <kbd>Ctrl+F</kbd> / <kbd>F3</kbd> / <kbd>Shift+F3</kbd> |
| Buscar | Reemplazar / Reemplazo múltiple | <kbd>Ctrl+R</kbd> / <kbd>Ctrl+Alt+M</kbd> |
| Buscar | Ir a la entrada / Ir al tiempo de vídeo | <kbd>Ctrl+G</kbd> / <kbd>F6</kbd> |
| Tiempos | Desplazar tiempos / Establecer retraso | <kbd>Ctrl+Shift+D</kbd> / <kbd>Ctrl+D</kbd> |
| Tiempos | Ajustar subtítulos / Límites de duración | <kbd>Alt+L</kbd> / <kbd>Ctrl+L</kbd> |
| Tiempos | Tiempo final +1 fotograma / −1 fotograma | <kbd>Alt+Z</kbd> / <kbd>Alt+X</kbd> |
| Herramientas | Corregir subtítulos / Control de calidad / Corrector ortográfico | <kbd>Ctrl+Shift+F</kbd> / <kbd>F8</kbd> / <kbd>F7</kbd> |
| Herramientas | Traducción automática / Conversión por lotes | <kbd>Ctrl+Shift+G</kbd> / <kbd>Ctrl+M</kbd> |
| Herramientas | Memoria de traducción / usar sugerencia 1–3 / validar | <kbd>F9</kbd> / <kbd>Ctrl+1–3</kbd> / <kbd>Ctrl+Enter</kbd> |
| Ver | Modo traductor / Vista previa del medio | <kbd>Ctrl+T</kbd> / <kbd>Ctrl+Q</kbd> |
| Ver | Desacoplar medio / Desacoplar línea de tiempo | <kbd>F10</kbd> / <kbd>F11</kbd> |
| Ver | Modo tiempo / Modo fotogramas | <kbd>F2</kbd> / <kbd>Ctrl+F2</kbd> |
| Medio | Cargar medio / Cerrar medio | <kbd>Ctrl+P</kbd> / <kbd>Ctrl+Shift+P</kbd> |
| Medio | Reproducir-Pausa / Reproducir selección / Detener | <kbd>Ctrl+Space</kbd> / <kbd>Alt+Space</kbd> / <kbd>Ctrl+Backspace</kbd> |
| Medio | Retroceder / Avanzar | <kbd>Alt+Left</kbd> / <kbd>Alt+Right</kbd> |
| Medio | Fotograma anterior / siguiente | <kbd>Num 4</kbd> / <kbd>Num 6</kbd> |
| Medio | Establecer tiempo inicial / final / Mover entrada | <kbd>Alt+C</kbd> / <kbd>Alt+V</kbd> / <kbd>Alt+M</kbd> |
| Medio | Iniciar entrada / Fin de entrada / Añadir entrada | <kbd>Num 0</kbd> / <kbd>Num .</kbd> / <kbd>Alt+Enter</kbd> |
| Transcripción | Insertar el tiempo actual | <kbd>Ctrl+J</kbd> |
| Ayuda | Ayuda | <kbd>F1</kbd> |

## Cambiar los atajos {#changing-shortcuts}

Abre **Ajustes › Atajos**.

1. Elige una **Categoría** (Archivo, Editar, Tiempos, Medio...). La lista muestra cada comando con su atajo actual entre corchetes.
2. Selecciona un comando y pulsa la nueva combinación de teclas en la casilla **Atajo**. Si las teclas ya están en uso, Tero te dice por qué comando.
3. Para conservar tu propio juego, haz clic en **Guardar...** y ponle un nombre al ajuste. Cambia de ajuste desde la lista **Ajuste** y haz clic en **Aplicar**.

Los ajustes de atajos se guardan como archivos `.key` en la carpeta `Shortcuts` (en macOS, en la carpeta `tero` de tu carpeta personal), así que puedes copiarlos a otra computadora.

# Ajustes {#preferences}

Abre **Editar › Ajustes...** (<kbd>Alt+S</kbd>). Elige una página a la izquierda; los cambios se aplican en cuanto los haces.

## General {#general}

![Settings: General](../images/set_general.png)

| Opción | Qué hace |
|---|---|
| Idioma | Idioma de la interfaz. |
| Referencia web | Sitio web que usa <kbd>F4</kbd> para buscar una palabra (`%s` se sustituye por la palabra). |
| Modo de código de tiempo | Media (milisegundos) o SMPTE (fotogramas). |
| Velocidad de fotogramas / codificación / formato predeterminados | Se usan para los archivos nuevos y cuando no se pueden detectar. |
| Desplazamiento de tiempo (ms) | Paso que usan los comandos de desplazamiento rápido. |
| Umbral de detección de segmentos de diálogo (rms) | Volumen a partir del cual Detectar segmentos de diálogo considera que el audio es voz. |
| Copia de seguridad automática cada (minutos) | Intervalo de las copias; 0 las desactiva. |
| Comillas / Reemplazar " y ' al escribir | Estilo de las comillas tipográficas y si convertir las rectas mientras escribes. |
| Mostrar ventana de bienvenida, Usar el diálogo de archivos de Tero | La ventana de inicio y el diálogo propio de Tero para abrir y guardar en lugar del del sistema. |
| Confirmar al borrar subtítulos / Solicitar FPS / Solicitar codificación / Confirmar al guardar con errores | Qué confirmaciones pide Tero. |
| Interpretar etiquetas en la lista, Mostrar errores en la lista | Dibujar la cursiva, etc. en la lista, y mostrar los iconos de error. |
| Mostrar pausa en la línea de tiempo, Mostrar barra de CPS, Escribir BOM al guardar | Detalles de visualización y de guardado. |
| Los paréntesis ( ) marcan texto para personas con discapacidad auditiva | Tratar el texto entre paréntesis como texto para personas con discapacidad auditiva, además del que va entre corchetes. |

## Convenciones {#conventions}

![Settings: Conventions](../images/set_conventions.png)

El **Perfil** activo y sus reglas: duración de un subtítulo nuevo, duración mínima (y por palabra), duración máxima, pausa mínima (en ms o fotogramas), máximo de líneas, CPS, WPM, CPL (para entradas de varias líneas y de una línea), caracteres excluidos del recuento de CPS, ajuste a cambios de plano y encadenamiento en fotogramas, caracteres repetibles y prohibidos, y si añadir "..." al dividir una entrada. Ver [capítulo 11](#quality-control).

## Apariencia {#appearance}

![Settings: Appearance](../images/set_appearance.png)

Tema (automático, claro u oscuro), **Modo de lista** (Lista o Bloque), tamaños de fuente de la lista y del cuadro de texto, los colores, borde, sombra, fondo y tamaño de los subtítulos dibujados sobre el vídeo, y los colores de la forma de onda y de las entradas en la línea de tiempo.

## Atajos {#shortcuts}

![Settings: Shortcuts](../images/set_shortcuts.png)

Ajustes de atajos y atajos individuales. Ver [capítulo 13](#keyboard-shortcuts).

## Reproductor {#media-player}

![Settings: Media player](../images/set_mediaplayer.png)

| Opción | Qué hace |
|---|---|
| Reproducción automática al cargar vídeo | Empieza a reproducir en cuanto se abre un vídeo. |
| mpv gestiona los subtítulos en la vista previa | Deja que mpv dibuje los subtítulos (con todos los estilos ASS) en lugar de la capa de Tero. |
| Usar decodificación de vídeo por hardware | Usa la tarjeta gráfica para decodificar el vídeo. Desactívalo si la imagen se ve negra o rota. |
| Mostrar el fotograma al arrastrar un borde de entrada en la línea de tiempo | Vista previa del fotograma en directo mientras arrastras. |
| Extraer la forma de onda automáticamente al cargar un vídeo | No hace falta ejecutar Extraer forma de onda a mano. |
| Tiempo de salto (ms) | Tamaño del salto de Retroceder y Avanzar. |
| Paso de fotogramas | Fotogramas que se mueven con Fotograma anterior/siguiente. |
| Opciones adicionales de mpv | Líneas `opción=valor` extra que se pasan a mpv, para usuarios avanzados. |

## Herramientas {#tools}

![Settings: Tools](../images/set_tools.png)

Rutas de **FFmpeg**, **PySceneDetect**, **Whisper.cpp**, **Faster-Whisper**, **yt-dlp** (con un botón **Actualizar**) y **Tesseract**, además de tu **Clave API de ElevenLabs**. Haz clic en el nombre de una herramienta para abrir su sitio web, y en **...** para buscar el programa. Deja una ruta vacía si no usas esa herramienta.

# Solución de problemas y preguntas frecuentes {#troubleshooting}

La mayoría de los problemas vienen de un programa auxiliar que falta o de una velocidad de fotogramas o codificación incorrecta. Comprueba esto primero.

| Problema | Qué probar |
|---|---|
| "No se pueden encontrar las bibliotecas necesarias para ejecutar el reproductor mpv integrado" | Falta libmpv. Ejecuta **Ayuda › Asistente de configuración...** y descárgalo (en Linux, instala `libmpv` con tu gestor de paquetes). |
| El vídeo se ve negro o va a saltos | En Ajustes › Reproductor, desactiva (o activa) **Usar decodificación de vídeo por hardware** y vuelve a abrir el vídeo. Actualiza los controladores de la tarjeta gráfica. |
| No aparece la forma de onda | Asegúrate de que FFmpeg está configurado en Ajustes › Herramientas y usa **Medio › Extraer forma de onda...**. Los vídeos sin pista de audio no tienen forma de onda. |
| Cargar medio desde URL dejó de funcionar | Los sitios cambian a menudo. Haz clic en **Actualizar** junto a YT-DLP en Ajustes › Herramientas. |
| No aparece PySceneDetect | Instálalo y configura su ruta en Ajustes › Herramientas (o reinicia Tero para que lo encuentre solo). |
| Audio a texto no hace nada o va muy lento | Comprueba la ruta del motor y que haya un modelo descargado. Prueba un modelo más pequeño o cuantizado, o Faster-Whisper con una tarjeta NVIDIA. |
| Las letras con tilde o no latinas se ven mal | La codificación se adivinó mal. Activa **Solicitar codificación antes de cargar un archivo** y vuelve a abrirlo, o elige la codificación correcta en Guardar como. Guarda en UTF-8 cuando el formato lo permita. |
| Los subtítulos se desfasan cada vez más | La velocidad de fotogramas es incorrecta. Prueba **Editar › Tiempos › Sincronizar con el audio...**, pon los FPS de entrada/salida correctos en la barra de herramientas, o usa **Editar › Tiempos › Ajustar subtítulos...**. |
| Los subtítulos van adelantados o atrasados lo mismo en todo el archivo | Usa **Sincronizar con el audio...** para averiguar el desfase, **Desplazar tiempos...** o **Establecer retraso...**, o **Desplazamiento de vídeo...** si el vídeo tiene metraje extra al principio. |
| "No se pudo ejecutar Tesseract" al importar un SUP | Comprueba la ruta de Tesseract en Ajustes › Herramientas y vuelve a descargar el idioma del OCR. |
| Tero se cerró antes de que guardara | Usa **Archivo › Restaurar copia de seguridad...**. |
| Tero muestra "Access violation" o se cierra de golpe | Tero guarda los detalles en `TeroSubtitler-crash.log`, en tu carpeta temporal (`%TEMP%` en Windows, `/tmp` en Linux) o en `~/Library/Logs` en macOS. Adjunta ese archivo cuando informes del problema en [GitHub Issues](https://github.com/URUWorks/TeroSubtitler/issues). |
| Un atajo no hace nada | Puede que lo use otro comando o el sistema. Revísalo en Ajustes › Atajos. |
| Quiero empezar de cero con los ajustes predeterminados | Cierra Tero y borra `tero.cfg` (ver [capítulo 2](#installation)). |

## Obtener ayuda {#getting-help}

- Informa de errores y pide funciones en [GitHub Issues](https://github.com/URUWorks/TeroSubtitler/issues).
- Habla con otros usuarios en el [Discord](https://discord.gg/EqzXEa8pHK) del proyecto.
- Mira qué cambió en cada versión en **Ayuda › Buscar actualizaciones...** o en `changelog.txt`.

# Cómo sincronizar subtítulos con el vídeo {#sync-subtitles}

Usa **Ajustar subtítulos** cuando los subtítulos empiezan bien pero se van desfasando a medida que avanza el vídeo, o cuando tanto el principio como el final están mal. Tero vuelve a calcular los tiempos de todo el archivo a partir de dos puntos que le indicas.

## Antes de empezar {#before-you-start}

- Abre el subtítulo con **Archivo › Abrir subtítulo...** y el vídeo con **Medio › Cargar medio...**.
- Fíjate qué tipo de problema tienes. Si todas las líneas van adelantadas o atrasadas **lo mismo**, sigue en cambio [Cómo corregir el retraso de los subtítulos](#fix-subtitle-delay). Si el desfase es de un 4%, seguramente la velocidad de fotogramas está mal: mira [Cómo convertir de 23,976 a 25 FPS](#convert-fps).

## Pasos {#steps}

1. Elige **Editar › Tiempos › Ajustar subtítulos...** (<kbd>Alt+L</kbd>) y deja marcado **Sencillo**.
2. Reproduce el vídeo hasta el momento en que se dice de verdad la **primera** línea y ponlo en pausa. Haz clic en el botón azul junto a **Primera línea hablada** para tomar la posición actual del vídeo. Si escribes un tiempo en la casilla, el vídeo salta ahí, así puedes comprobarlo.
3. Ve al momento en que se dice la **última** línea y haz lo mismo con **Ultima línea hablada**.
4. Haz clic en **Aplicar**. Tero estira y desplaza todas las entradas entre esos dos puntos.
5. Reproduce algunas líneas de la mitad del vídeo para comprobar el resultado.

![Ajustar subtítulos: indica los tiempos reales de la primera y la última línea hablada, o usa Avanzado para añadir más puntos.](../images/g_adjust.png)

## Cuando dos puntos no alcanzan {#when-two-points-are-not-enough}

Si el subtítulo se desfasa de forma irregular (por ejemplo, una versión con otro montaje o con cortes publicitarios), elige **Avanzado**. Elige una entrada con **Subtítulo #**, indica el tiempo que debería tener (el botón azul toma la posición del vídeo) y haz clic en **+** para añadirla a la lista. Repite con varias entradas repartidas por el vídeo y haz clic en **Aplicar**.

## Consejos {#tips}

- Todo se puede deshacer con <kbd>Ctrl+Z</kbd>.
- Para corregir una sola línea, selecciónala y usa **Establecer tiempo inicial** (<kbd>Alt+C</kbd>) y **Establecer tiempo final** (<kbd>Alt+V</kbd>) mientras se reproduce el vídeo, o arrastra sus bordes en la línea de tiempo ([capítulo 7](#media-and-timeline)).
- Para que los subtítulos empiecen y terminen en los cortes del vídeo, mira el [capítulo 8](#shot-changes).

# Cómo convertir SRT a ASS {#convert-srt-to-ass}

Para convertir un subtítulo a otro formato basta con elegir otro tipo de archivo al guardar. Esta guía usa SRT a ASS, pero los mismos pasos sirven para cualquiera de los más de 45 formatos que admite Tero.

## Pasos {#steps}

1. Abre el archivo `.srt` con **Archivo › Abrir subtítulo...** (<kbd>Ctrl+O</kbd>).
2. Elige **Archivo › Guardar subtítulo como...**.
3. En la lista de tipos de archivo, abajo a la derecha, elige **Advanced SubStation Alpha (\*.ass)**.
4. Escribe un nombre y haz clic en **Guardar**. Tero añade la extensión `.ass` por ti.

![La lista de tipos de archivo del diálogo de guardar decide el formato.](../images/g_saveas.png)

Si Tero avisa de que los subtítulos incumplen alguna regla (por ejemplo, una línea demasiado rápida para leer), puedes guardar igual: el aviso viene de los controles de calidad ([capítulo 11](#quality-control)), no de la conversión.

## Qué cambia en el archivo {#what-changes-in-the-file}

- La negrita, la cursiva y el subrayado pasan a ser etiquetas ASS (`{\i1}...{\i0}`), y los saltos de línea pasan a ser `\N`.
- Tero escribe un estilo **Default** estándar, así el archivo se ve bien en cualquier reproductor.
- La columna **Estilo/Actor** permite asignar un nombre de estilo o de actor a cada entrada antes de guardar.

La conversión al revés (ASS a SRT) funciona igual, pero SRT no puede conservar estilos ni posiciones.

## Convertir muchos archivos {#converting-many-files}

Usa **Herramientas › Conversión por lotes...** (<kbd>Ctrl+M</kbd>): añade los archivos o una carpeta entera, elige el **Formato** y la **Carpeta** de salida y haz clic en **Aplicar** ([capítulo 12](#more-tools)).

# Cómo corregir el retraso de los subtítulos {#fix-subtitle-delay}

Cuando todos los subtítulos aparecen demasiado pronto o demasiado tarde por la misma cantidad, muévelos todos de una vez con **Desplazar tiempos**.

## Averigua el retraso {#find-out-the-delay}

1. Abre el subtítulo y el vídeo.
2. Selecciona la primera entrada y anota su tiempo inicial.
3. Reproduce el vídeo y ponlo en pausa donde se dice de verdad esa línea. La diferencia entre los dos tiempos es el retraso. Si las líneas aparecen **antes** de tiempo, necesitan un desplazamiento **+**; si aparecen **tarde**, uno **−**.

## Desplaza todas las entradas {#shift-every-entry}

1. Elige **Editar › Tiempos › Desplazar tiempos...** (<kbd>Ctrl+Shift+D</kbd>).
2. En **Desplazamiento**, elige **+** (más tarde) o **−** (más temprano) y escribe el retraso, por ejemplo `00:00:01:12` (un segundo y 12 fotogramas, 1,5 s a 25 fps; en modo Media escribirías `00:00:01.500`).
3. Elige **Absoluto**. Con un vídeo cargado, Tero marca **Relativo** por defecto, que trabaja a partir de la posición del vídeo.
4. En **Alcance**, elige **Todos las entradas** (o **Desde la entrada seleccionada** si solo está mal la segunda mitad del archivo).
5. Haz clic en **Aplicar** y reproduce algunas líneas para comprobarlo.

![Desplazar tiempos con un desplazamiento absoluto aplicado a todas las entradas.](../images/g_shift.png)

**Establecer retraso...** (<kbd>Ctrl+D</kbd>) hace lo mismo con menos opciones:

![Establecer retraso: una dirección, una cantidad y el alcance.](../images/g_delay.png)

## Otras formas {#other-ways}

- Selecciona todas las entradas (<kbd>Ctrl+A</kbd>) y arrástralas en la línea de tiempo: todas las seleccionadas se mueven juntas.
- Si el vídeo tiene metraje extra al principio (una cuenta atrás, barras o un logo), usa **Medio › Desplazamiento de vídeo...**. Tero muestra entonces los subtítulos en su sitio sin cambiar sus tiempos.
- Si el retraso crece con el tiempo, el problema es un desfase progresivo: mira [Cómo sincronizar subtítulos con el vídeo](#sync-subtitles).

# Cómo convertir de 23,976 a 25 FPS {#convert-fps}

Las películas se ruedan a 23,976 (o 24) fotogramas por segundo, pero muchas versiones de televisión en Europa van a 25 fps. La versión a 25 fps habitual simplemente se reproduce un 4% más rápido (una película de 100 minutos dura unos 96), y los subtítulos tienen que acortarse en la misma proporción.

## Pasos {#steps}

1. Abre el subtítulo. Si Tero pregunta la velocidad de fotogramas, elige aquella para la que se hizo el subtítulo, **23,976**.
2. En la barra de herramientas, comprueba que la primera casilla (**FPS de entrada**) diga **23.976**.
3. Abre la segunda casilla (**FPS de salida**) y elige **25**. Tero recalcula todos los tiempos de una vez.
4. Abre el vídeo a 25 fps y comprueba algunas líneas del principio y del final.
5. Guarda el subtítulo.

![Las casillas de FPS de entrada (izquierda) y de salida (derecha) en la barra de herramientas.](../images/g_fps.png)

Cada entrada conserva sus números de fotograma, así que la conversión es exacta. Si elegiste un valor equivocado, deshazlo con <kbd>Ctrl+Z</kbd>.

## Conviene saber {#good-to-know}

- Los mismos pasos sirven en la otra dirección (de 25 a 23,976) y para cualquier otro par, como de 24 a 25 o de 29,97 a 25.
- Si el vídeo a 25 fps **dura lo mismo** que el original (se convirtió repitiendo fotogramas, no acelerándolo), no hace falta convertir los subtítulos: deja las casillas de FPS como están.
- Para convertir muchos archivos a la vez, usa **Herramientas › Conversión por lotes...** e indica **FPS de entrada** y **Salida FPS** (ver [Cómo convertir muchos subtítulos a la vez](#batch-convert-subtitles)).

# Cómo generar subtítulos con Whisper {#generate-subtitles-whisper}

**Audio a texto** escucha el vídeo y escribe por ti subtítulos con tiempos, usando el reconocimiento de voz Whisper de OpenAI. Funciona en tu propia computadora, así que no se sube nada.

## Antes de empezar {#before-you-start}

- Instala un motor: **Whisper.cpp** (cualquier computadora) o **Faster-Whisper** (más rápido, y aprovecha las tarjetas gráficas NVIDIA). Descárgalos desde **Ayuda › Asistente de configuración...** o indica sus rutas en Ajustes › Herramientas.
- Abre el vídeo con **Medio › Cargar medio...**.

## Pasos {#steps}

1. Elige **Medio › Audio a texto...**.
2. Elige el **Motor**, haz clic en **...** junto a **Modelo**, elige un modelo y haz clic en **Descargar**. *small* o *large-v3-turbo* son buenos puntos de partida; los modelos más grandes son más precisos pero más lentos.
3. Elige el **Idioma** hablado, o deja **Detección automática**.
4. Elige **Cargar subtítulos después de la transcripción** y marca **Segmentación inteligente**, para que las entradas sigan las reglas de velocidad de lectura y longitud de línea de tu perfil de convenciones.
5. Haz clic en **Generar** y espera. Los vídeos largos tardan, sobre todo con modelos grandes en el procesador.

![Elige y descarga un modelo de Whisper.](../images/g_models.png)

![La ventana Audio a texto.](../images/dlg_audiototext.png)

## Después de transcribir {#after-transcribing}

- Lee todo el texto con el vídeo: la transcripción automática es un primer borrador.
- Pasa **Herramientas › Control de calidad...** (<kbd>F8</kbd>) y **Herramientas › Corrector ortográfico...** (<kbd>F7</kbd>) antes de entregar ([capítulo 11](#quality-control)).
- Con Faster-Whisper, **Identifica a los hablantes en Actor** escribe *Actor 1*, *Actor 2*... en el Actor de cada entrada ([capítulo 9](#audio-to-text)).
- Si ya tienes el guion, marca **Sincronizar los textos actuales (solo los tiempos)** para conservar tu texto y tomar del audio solo los tiempos.

# Cómo editar subtítulos de Blu-ray {#edit-bluray-subtitles}

Los subtítulos de Blu-ray (archivos `.sup`) son imágenes, no texto. Tero lee las imágenes con el OCR de Tesseract, las convierte en texto editable y puede volver a generar un `.sup` nuevo cuando terminas.

## Antes de empezar {#before-you-start}

Asegúrate de tener **Tesseract** instalado: descárgalo desde **Ayuda › Asistente de configuración...** o indica su ruta en Ajustes › Herramientas.

## Pasa el SUP a texto {#turn-the-sup-into-text}

1. Elige **Archivo › Importar › Blu-ray SUP...** y abre el archivo `.sup`. Tero muestra cada imagen con sus tiempos.
2. Elige el **Idioma** de los subtítulos. Haz clic en **...** para descargar otro idioma.
3. Haz clic en **OCR**. El texto reconocido aparece junto a cada imagen. Haz clic en una fila para comparar la imagen con su texto.
4. Haz clic en **Importar** para cargar las entradas en la lista de subtítulos.

![Importar Blu-ray SUP después del OCR: arriba la imagen de la entrada seleccionada, abajo el texto reconocido.](../images/g_importsup.png)

## Limpia el texto {#clean-up-the-text}

El OCR puede confundir letras parecidas (l e I, 0 y O) o marcar una línea como cursiva cuando no lo es, como la entrada 8 de la captura. Lee el texto comparándolo con las imágenes y después pasa **Herramientas › Corregir subtítulos...** con el **Guión OCR** en tu idioma: corrige los errores de OCR más habituales. Termina con el corrector ortográfico (<kbd>F7</kbd>).

## Guarda el resultado {#save-the-result}

- Para entregar un subtítulo de texto, usa **Archivo › Guardar subtítulo como...** y elige el formato, por ejemplo SubRip.
- Para crear un subtítulo de Blu-ray nuevo, elige **Archivo › Exportar › Blu-ray SUP / BDN / VobSub...**, elige la **Fuente**, el **Tamaño**, los **Margenes** y la **Resolución de video**, y haz clic en **Guardar...**. La vista previa muestra cómo se verá el texto.

![Exportar Blu-ray SUP: fuente, tamaño, márgenes y resolución, con vista previa.](../images/g_exportsup.png)

# Cómo crear subtítulos a partir del audio {#create-subtitles-from-audio}

Esta guía muestra cómo hacer subtítulos a mano, usando la forma de onda del audio para colocar cada línea. Para que Tero escriba el texto por ti, mira [Cómo generar subtítulos con Whisper](#generate-subtitles-whisper).

## Antes de empezar {#before-you-start}

1. Elige **Archivo › Nuevo proyecto** (<kbd>Ctrl+N</kbd>) y abre el vídeo o el audio con **Medio › Cargar medio...**.
2. Asegúrate de que la forma de onda se ve en la línea de tiempo. Si no, usa **Medio › Extraer forma de onda...** (hace falta FFmpeg).

## Opción 1: que Tero encuentre la voz {#option-1-let-tero-find-the-speech}

Elige **Medio › Detectar segmentos de diálogo...**. Tero crea una entrada vacía en cada parte del audio donde hay voz. Reemplaza todas las entradas existentes, así que úsalo en un proyecto nuevo. Después selecciona cada entrada, pulsa <kbd>Alt+Space</kbd> para escucharla y escribe lo que se dice.

![Después de Detectar segmentos de diálogo: una entrada por cada fragmento de voz de la forma de onda.](../images/g_segments.png)

## Opción 2: dibuja cada línea sobre la forma de onda {#option-2-draw-each-line-on-the-waveform}

1. Arrastra sobre la forma de onda encima de un fragmento de voz para seleccionarlo. Usa Shift+rueda para acercar.
2. Haz clic derecho en la selección y elige **Añadir entrada**, o pulsa <kbd>Alt+Enter</kbd>.
3. Escribe el texto en el editor. Arrastra los bordes de la entrada en la línea de tiempo para ajustarla.

![Haz clic derecho en una selección de la línea de tiempo para añadir una entrada.](../images/g_timeline_menu.png)

## Opción 3: marca los tiempos mientras escuchas {#option-3-time-as-you-listen}

Reproduce el vídeo y pulsa **<kbd>Num 0</kbd>** cuando empieza una línea y **<kbd>Num .</kbd>** cuando termina. Tero crea una entrada cada vez; escribe el texto después.

## Consejos {#tips}

- En Ajustes › General, el **umbral de detección de segmentos de diálogo** decide qué volumen debe tener el audio para contar como voz.
- Si prefieres escribir primero toda la transcripción, usa **Ver › Modo de transcripción** y conviértela después en entradas con tiempos con **Archivo › Importar › Texto sin formato...** y *Sincronizar con el audio tras la importación* ([capítulo 10](#translation)).

# Cómo traducir subtítulos {#translate-subtitles}

El **Modo traductor** muestra el original y la traducción lado a lado, con los mismos tiempos, así solo tienes que escribir la traducción.

## Pasos {#steps}

1. Abre el subtítulo original con **Archivo › Abrir subtítulo...**.
2. Pulsa <kbd>Ctrl+T</kbd> (**Ver › Modo traductor**). Aparecen una columna **Traducción** y un segundo cuadro de texto.
3. Selecciona cada entrada y escribe su traducción en el cuadro de texto de la derecha. Los contadores de CPS y de caracteres por línea también funcionan para la traducción.
4. Guarda la traducción como archivo propio con **Archivo › Guardar traducción como...**, o guarda ambos juntos con **Archivo › Guardar proyecto...** (`.stp`).

![Modo traductor: el original a la izquierda y la traducción a la derecha.](../images/translator_mode.png)

## Adelanta trabajo {#get-a-head-start}

- **Herramientas › Traducción automática...** (<kbd>Ctrl+Shift+G</kbd>) llena la columna Traducción con Google Translate. Revisa siempre el resultado.
- Una **memoria de traducción** sugiere oraciones que ya tradujiste antes (**Herramientas › Memoria de traducción**, <kbd>F9</kbd>), y la **Terminología** muestra la traducción aprobada de los términos clave ([capítulo 10](#translation)).

![La traducción automática llena la columna Traducción.](../images/dlg_translate.png)

## Antes de entregar {#before-delivering}

Pasa el corrector ortográfico, Corregir subtítulos y Control de calidad con la **Fuente** en **Traducción**, para que revisen el texto traducido.

# Cómo incrustar subtítulos en un vídeo {#burn-subtitles-into-video}

Los subtítulos incrustados se dibujan dentro de la imagen, así se ven en cualquier reproductor y no se pueden desactivar. Tero lo hace con FFmpeg.

## Pasos {#steps}

1. Abre el subtítulo y el vídeo, y revisa los subtítulos por última vez.
2. Elige **Archivo › Exportar › Vídeo con subtítulos incrustados...**.
3. Elige el **Formato** del contenedor (por ejemplo MP4).
4. En **Subtítulos**, elige la **Fuente**, el **Tamaño**, el **Color** y, si quieres un fondo detrás del texto, la **Caja** y su color.
5. En **Vídeo** y **Audio**, elige la resolución y los códecs. En **Otros** puedes recortar, encuadrar, rotar o desentrelazar.
6. Haz clic en **Generar** y elige dónde guardar el vídeo nuevo.

![Generar vídeo: fuente, tamaño, color y caja de los subtítulos incrustados.](../images/g_hardsub.png)

## Consejos {#tips}

- FFmpeg tiene que estar configurado en Ajustes › Herramientas.
- La codificación puede tardar bastante en vídeos largos o de alta resolución.
- Para ver antes cómo queda, usa **Medio › Vista previa web...**, que reproduce el vídeo con tus subtítulos en el navegador.

# Cómo agregar pistas de subtítulos a un vídeo {#add-subtitle-tracks-to-video}

Las pistas de subtítulos viajan dentro del archivo de vídeo, y quien lo mira las activa y desactiva en el reproductor. Tero copia el vídeo y el audio tal cual, así que tarda segundos y la imagen no se toca.

## Pasos {#steps}

1. Abre el subtítulo y el vídeo.
2. Elige **Archivo › Exportar › Vídeo con pistas de subtítulos...**. La lista muestra las pistas de subtítulos que ya tiene el vídeo y el subtítulo abierto en Tero (y la traducción, en el modo de traducción).
3. Para sumar otros archivos, haz clic en **Agregar archivo...**. Se puede agregar cualquier formato que abra Tero, y también imágenes de Blu-ray (`.sup`) y VobSub (`.idx` + `.sub`). Un nombre como `pelicula.spa.forced.srt` completa el idioma y la marca de forzada.
4. Selecciona cada pista y elige su **Idioma**, su **Título** (por ejemplo *SDH* o *Carteles*) y si es la **Pista predeterminada** o **Forzada**. Desmarca las pistas que no quieras en el vídeo nuevo.
5. En **Guardar como**, elige Matroska (`.mkv`), MP4 o MOV, haz clic en **Guardar...** y elige el nombre del vídeo nuevo.

## Consejos {#tips}

- Matroska conserva los estilos ASS, las fuentes adjuntas al vídeo y los subtítulos de imagen. MP4 y MOV solo admiten texto (`mov_text`): se pierden los estilos y las pistas de imagen se desmarcan.
- Una pista forzada se muestra aunque los subtítulos estén desactivados. Úsala para carteles y para diálogos en otro idioma.
- El desplazamiento de vídeo (**Medio › Desplazamiento de vídeo...**) se aplica al subtítulo abierto en Tero, para que sus tiempos coincidan con el vídeo.
- FFmpeg debe estar configurado en Ajustes › Herramientas.

# Cómo revisar subtítulos según las pautas de Netflix {#check-netflix-guidelines}

Tero incluye las reglas de subtitulado de Netflix, Amazon, Disney, la BBC y otros. Elige el perfil adecuado y Tero marca cada línea que incumple una regla, corrige los problemas habituales y te da un informe final.

## Pasos {#steps}

1. Elige **Editar › Ajustes... › Convenciones** y elige el **Perfil** que corresponda a tu cliente y tu idioma, por ejemplo un perfil de Netflix.
2. En **Ajustes › General**, comprueba que **Mostrar errores en la lista** esté activado. Los iconos bajo los números de entrada marcan ahora las reglas incumplidas.
3. Pasa **Herramientas › Corregir subtítulos...** (<kbd>Ctrl+Shift+F</kbd>). Revisa los cambios propuestos, desmarca los que no quieras y haz clic en **Aplicar**.
4. Pasa **Herramientas › Corrector ortográfico...** (<kbd>F7</kbd>).
5. Pasa **Herramientas › Control de calidad...** (<kbd>F8</kbd>) como informe final: lista todos los problemas que quedan sin cambiar nada. Haz doble clic en una fila para ir a la entrada.

![Elige el perfil de convenciones en Ajustes › Convenciones.](../images/set_conventions.png)

![Corregir subtítulos: comprobaciones a la izquierda, cambios propuestos a la derecha.](../images/dlg_fixsubtitles.png)

![Control de calidad: el informe final.](../images/dlg_qualitycheck.png)

## Cambios de plano {#shot-changes}

Netflix pide que los subtítulos empiecen y terminen a unos fotogramas de un corte. Detecta los cortes con **Medio › Cambios de plano...** y usa después las opciones de *Ajustar* de Corregir subtítulos ([capítulo 8](#shot-changes)).

# Cómo ajustar los subtítulos a los cambios de plano {#snap-to-shot-changes}

Las pautas profesionales piden que los subtítulos empiecen y terminen a un par de fotogramas de un corte, para que una línea no aparezca o desaparezca justo antes o después de que cambie la imagen. Tero encuentra los cortes del vídeo y lleva hasta ellos los bordes de las entradas cercanas.

## Antes de empezar {#before-you-start}

- Abre el subtítulo y su vídeo.
- Elige el perfil de convenciones de tu cliente en **Editar › Ajustes... › Convenciones**. El perfil decide qué distancia a un corte cuenta como "cerca" (*Shot change snap / threshold*) y cuántos fotogramas hay que dejar respecto al corte (*Snap in cues after SC*, *Snap out cues before SC*).

## Encontrar los cortes {#find-the-cuts}

1. Elige **Medio › Cambios de plano...**.
2. Deja **Aplicación para detección** en **Tero (integrado)** y haz clic en **Detectar**. Los tiempos de los cortes aparecen en la lista. Si falta un corte o un movimiento de cámara se tomó como corte, cambia la **Sensibilidad de detección**: con el detector integrado la lista se actualiza al instante.
3. Haz clic en **Aplicar**. Los cortes aparecen como líneas verticales en la línea de tiempo, y Tero los recuerda la próxima vez que abras este vídeo.

![Un corte en la línea de tiempo: la entrada 2 termina justo antes y la entrada 3 empieza justo después.](../images/g_sc_timeline.png)

## Ajustar todas las entradas de una vez {#snap-all-the-entries-at-once}

1. Pasa **Herramientas › Corregir subtítulos...** (<kbd>Ctrl+Shift+F</kbd>).
2. Marca **Ajustar tiempos a cambios de plano**. Desmarca las comprobaciones que no quieras pasar ahora, porque Corregir subtítulos aplica todo lo que está marcado.
3. Revisa la lista de la derecha. *Ajustar entrada a cambio de plano* lleva un inicio hasta el corte, *Ajustar salida a cambio de plano* lleva un final a unos fotogramas antes del corte, y *Ajustar entrada lejos del cambio de plano* aleja hasta una distancia segura un inicio que está cerca de un corte, pero no lo bastante para pegarse a él.
4. Haz clic en **Aplicar**.

![Corregir subtítulos con Ajustar tiempos a cambios de plano: los inicios van al corte y los finales a dos fotogramas antes.](../images/g_fix_snap.png)

## Corregir una entrada a mano {#fix-one-entry-by-hand}

Arrastra el borde de una entrada en la línea de tiempo: se pega solo a un corte cercano. Mantén pulsado Ctrl mientras arrastras para colocarlo libremente. Desde el menú contextual de la línea de tiempo también puedes saltar al cambio de plano anterior o siguiente, insertar uno en el cursor o borrar uno que esté mal.

## Consejos {#tips}

- **Encadenamiento de entradas**, en Corregir subtítulos, cierra las pausas pequeñas entre entradas para que no parpadeen.
- Todo se puede deshacer con <kbd>Ctrl+Z</kbd>.
- El [capítulo 8](#shot-changes) explica en detalle las herramientas de cambios de plano, incluida la importación de cortes desde un EDL o un XML.

# Cómo convertir muchos subtítulos a la vez {#batch-convert-subtitles}

La conversión por lotes pasa una carpeta entera de subtítulos a otro formato de una sola vez, por ejemplo una temporada de archivos SRT a WebVTT para un reproductor web.

## Pasos {#steps}

1. Elige **Herramientas › Conversión por lotes...** (<kbd>Ctrl+M</kbd>). También puedes abrirla desde la pantalla de bienvenida.
2. Haz clic en **Escanear...** y elige la carpeta con los archivos. Tero agrega todos los subtítulos que reconoce en esa carpeta (no en sus subcarpetas). Usa **Agregar...** para elegir archivos sueltos.
3. Quita los que no quieras: selecciona las filas y haz clic en **Remover**. **Seleccionar todo** e **Invertir** ayudan con listas largas.
4. En **Salida**, elige la **Carpeta** para los archivos nuevos, el **Formato** y la **Codificación**. UTF-8 es lo correcto para casi cualquier reproductor actual.
5. Haz clic en **Aplicar**. Una marca en la columna **Estado** indica cada archivo convertido.

![Cinco archivos SRT convertidos a WebVTT: cada uno tiene su marca en la columna Estado.](../images/g_batch.png)

## Conviene saber {#good-to-know}

- Los archivos nuevos conservan el nombre y llevan la extensión del nuevo formato; por ejemplo, *episode\_01.srt* pasa a ser *episode\_01.vtt*.
- Usa una carpeta vacía para la salida. Si la carpeta ya tiene archivos, Tero pregunta antes de seguir, y los archivos con el mismo nombre se reemplazan.
- Los archivos originales nunca se modifican.
- Para cambiar también la velocidad de fotogramas, indica **FPS de entrada** (la velocidad para la que se hicieron los archivos) y **Salida FPS**. Igual que en [Cómo convertir de 23,976 a 25 FPS](#convert-fps), se conservan los números de fotograma, así que de 23,976 a 25 todos los tiempos quedan un 4% más cortos. Deja las dos casillas iguales para mantener los tiempos.

# Cómo crear subtítulos a partir de una transcripción {#subtitles-from-transcript}

Si ya tienes el texto (un guion, una transcripción o una traducción sin tiempos), no hace falta volver a escribirlo ni temporizarlo línea por línea. Tero divide el texto en entradas y después busca en el audio el tiempo de cada una.

## Antes de empezar {#before-you-start}

- Guarda el texto como archivo de texto sin formato (`.txt`).
- Abre el vídeo con **Medio › Cargar medio...**. Para sincronizar hace falta el audio, y Audio a texto necesita Whisper y un modelo (ver [Cómo generar subtítulos con Whisper](#generate-subtitles-whisper)).

## Convertir el texto en entradas {#turn-the-text-into-entries}

1. Elige **Archivo › Importar › Texto sin formato...** y abre el archivo.
2. En **Crea una entrada para cada uno**, elige **Línea** si el texto ya tiene un subtítulo por línea, **Párrafo** para una entrada por bloque de texto, u **Oración** para que Tero lo divida siguiendo las reglas de largo de línea y velocidad de lectura de tu perfil de convenciones.
3. Marca **Reemplaza las entradas actuales** para empezar con la lista vacía, o déjalo sin marcar para sumar las entradas a las que ya tienes.
4. Deja marcado **Sincronizar con el audio tras la importación** y revisa el **Avance**.
5. Haz clic en **Importar**.

![Importar texto sin formato: una entrada por oración, sincronizada con el audio después de importar.](../images/g_importtext.png)

## Darles sus tiempos {#give-them-their-times}

Al importar las entradas se abre la ventana **Audio a texto** con **Sincronizar los textos actuales (solo los tiempos)** ya marcado.

1. Elige el **Idioma** del audio y un **Modelo**.
2. Haz clic en **Generar**. Whisper escucha el audio y anota cada palabra con su tiempo. Tero empareja esas palabras con las de tus entradas, y cada entrada toma los tiempos de sus propias palabras. Tu texto no cambia.
3. La barra de estado indica cuántas entradas se sincronizaron y cuántas palabras se encontraron en el audio.

![Audio a texto con Sincronizar los textos actuales: solo cambian los tiempos, el texto sigue siendo el tuyo.](../images/g_synctext.png)

## Revisar el resultado {#check-the-result}

- Reproduce el vídeo y revisa las líneas que Whisper no pudo oír bien, por ejemplo con música o cuando varias personas hablan a la vez.
- Pasa **Herramientas › Corregir subtítulos...** para corregir duraciones cortas y pausas, y ajusta las entradas a los cortes (ver [Cómo ajustar los subtítulos a los cambios de plano](#snap-to-shot-changes)).
- Puedes sincronizar así cualquier lista de entradas, no solo un texto importado: abre **Medio › Audio a texto...** y marca **Sincronizar los textos actuales (solo los tiempos)**.

# Cómo corregir subtítulos superpuestos o demasiado rápidos {#fix-overlapping-fast-subtitles}

Hay dos problemas que aparecen en casi todos los archivos: entradas que se superponen con la siguiente, y entradas que están en pantalla demasiado poco para la cantidad de texto (demasiados caracteres por segundo, o CPS). Tero marca los dos y corrige la mayoría de una sola pasada.

## Encontrar los problemas {#find-the-problems}

Activa **Mostrar errores en la lista** en **Editar › Ajustes... › General**. Unos iconos bajo el número de entrada marcan cada regla que incumple, y los tiempos de las entradas superpuestas se ponen en rojo. Deja el ratón sobre los iconos para leer los problemas.

![La entrada 5 empieza antes de que termine la 4: sus iconos indican que la duración es demasiado corta, que tiene demasiados CPS, que se superpone con la anterior y que una línea es demasiado larga.](../images/g_errors.png)

Las reglas (CPS máximo, duración mínima, pausa mínima, etc.) vienen del perfil de convenciones elegido en **Ajustes › Convenciones**.

## Corregir las superposiciones {#fix-the-overlaps}

1. Pasa **Herramientas › Corregir subtítulos...** (<kbd>Ctrl+Shift+F</kbd>).
2. Deja marcado **Corregir tiempo de visualización superpuesto**. Tero lleva el inicio de la entrada posterior a justo después del final de la anterior, dejando la pausa mínima de tu perfil. Si con eso la entrada se quedara sin tiempo en pantalla, acorta en cambio la entrada anterior.
3. **Corregir duración demasiado corta** alarga una entrada hasta la duración mínima cuando hay sitio antes de la siguiente.
4. Desmarca las comprobaciones que no quieras. Por ejemplo, **Eliminar textos para personas con discapacidad auditiva** borra descripciones de sonido como *\[DOOR CREAKS\]*.
5. Haz clic en **Aplicar**.

![Corregir subtítulos lleva el inicio de la entrada 5 a justo después de la 4 y divide su línea larga.](../images/g_fix_overlap.png)

## Frenar las entradas rápidas {#slow-down-fast-entries}

Corregir subtítulos no alarga una entrada solo porque tenga demasiados CPS, así que dale más tiempo a las entradas rápidas de alguna de estas formas:

- **Editar › Tiempos › Duración automática...** (<kbd>Ctrl+Shift+R</kbd>) calcula una duración a partir del texto: tantos milisegundos por carácter, por palabra y por línea. En **Aplicar si** elige **La nueva duración es mayor que la original** para que solo alargue, elige el **Alcance** y haz clic en **Aplicar**.
- **Editar › Tiempos › Extender duración › Extender tiempo final al siguiente** estira las entradas seleccionadas hasta la siguiente.
- Si no hay sitio para alargar una entrada, acorta su texto o únela con la siguiente.

![Duración automática, configurada para alargar entradas solamente.](../images/g_autodur.png)

Una entrada más larga puede ahora superponerse con la siguiente, así que pasa **Corregir subtítulos** otra vez y después **Herramientas › Control de calidad...** (<kbd>F8</kbd>) como informe final.

# Cómo identificar a los hablantes automáticamente {#identify-speakers}

Cuando Tero transcribe un vídeo, también puede averiguar quién habla y escribir *Actor 1*, *Actor 2*, etc. en el Actor de cada entrada (en la interfaz en inglés, *Speaker 1*, *Speaker 2*). Es un buen punto de partida para listas de diálogos, guiones de doblaje y subtítulos que nombran a cada hablante.

## Antes de empezar {#before-you-start}

- La identificación de hablantes necesita el motor **Faster-Whisper**; Whisper.cpp no puede hacerlo. Instálalo con **Ayuda › Asistente de configuración...** o indica su ruta en Ajustes › Herramientas.
- Abre el vídeo.

## Pasos {#steps}

1. Elige **Medio › Audio a texto...**.
2. Pon el **Motor** en **Faster-Whisper** y elige el **Idioma** y el **Modelo**.
3. Elige **Cargar subtítulos después de la transcripción** (o **Segmentación inteligente**). La opción no está disponible cuando las entradas se agregan mientras se transcribe, ni cuando solo se sincronizan los tiempos.
4. Marca **Identifica a los hablantes en Actor** e indica el número de hablantes si lo sabes. Deja 0 para que Tero lo averigüe.
5. Haz clic en **Generar**.

![Audio a texto con Faster-Whisper y dos hablantes.](../images/g_speakers.png)

## Ver y renombrar a los hablantes {#see-and-rename-the-speakers}

1. Activa **Ver › Columnas › Estilo/Actor** para ver en la lista el hablante de cada entrada.
2. Para darle a un hablante su nombre real, selecciona sus entradas (Ctrl+clic), escribe el nombre en el cuadro **Actor**, a la izquierda de la barra del editor, y pulsa Intro. El nombre va a todas las entradas seleccionadas y se suma a la lista del cuadro.
3. Haz clic en el botón de la persona, junto al cuadro, para editar la lista de actores.

![La columna Estilo/Actor muestra quién habla en cada entrada. El cuadro Actor está abajo a la izquierda.](../images/g_actors.png)

## Conviene saber {#good-to-know}

- La identificación de hablantes es un primer borrador: revísala, sobre todo cuando varias personas hablan a la vez.
- Para conservar los hablantes, guarda en un formato que almacene el actor, como Advanced SubStation Alpha (`.ass`). SubRip (`.srt`) no tiene dónde guardarlo.

# Cómo revisar la ortografía de los subtítulos {#spell-check-subtitles}

Tero revisa la ortografía con diccionarios Hunspell y además puede hacer muchos reemplazos fijos de una vez, algo muy práctico para nombres propios y los errores típicos de un traductor o de un OCR.

## Elegir el idioma {#choose-the-language}

Haz clic en el idioma de la barra de estado (abajo a la derecha) y elige el diccionario. Tero trae diccionarios de inglés, español, portugués, italiano y otros idiomas. Para sumar uno, copia sus archivos Hunspell `.aff` y `.dic` en la carpeta `Dictionaries`.

## Corregir una palabra mientras editas {#fix-one-word-while-you-edit}

Haz clic derecho sobre una palabra en el cuadro de texto. Si está mal escrita, las sugerencias aparecen arriba del menú: haz clic en una para reemplazar la palabra. **Referencia web...** (<kbd>F4</kbd>) busca la palabra en el sitio web configurado en Ajustes › General.

![Haz clic derecho sobre una palabra mal escrita para ver las sugerencias.](../images/g_spell_menu.png)

## Revisar todo el archivo {#check-the-whole-file}

1. Elige **Herramientas › Corrector ortográfico...** (<kbd>F7</kbd>). Si estás en Modo traductor, elige la **Fuente**: el texto o la traducción.
2. Tero se detiene en cada palabra desconocida y la muestra en **No se encontró** con sus **Sugerencias**.
3. Haz clic en **Cambiar** o **Cambiar todo** para usar la sugerencia elegida, en **Saltar** o **Saltar todo** para dejar la palabra, o en **Agregar** para aceptarla durante el resto de la sesión (útil para nombres).

![Corrector ortográfico.](../images/dlg_spellcheck.png)

## Corregir los mismos errores en todas partes {#fix-the-same-mistakes-everywhere}

1. Elige **Buscar › Reemplazo múltiple...** (<kbd>Ctrl+Alt+M</kbd>).
2. Escribe una palabra en **Buscar**, su reemplazo en **Reemplazar con** y haz clic en **+**. Repite con cada par. Marca **Expresión regular** para usar patrones, por ejemplo `\s{2,}` para convertir los espacios dobles en uno.
3. Haz clic en **Aplicar**. Tero hace todos los reemplazos en todas las entradas.

![Reemplazo múltiple: una lista de palabras y patrones para reemplazar de una vez.](../images/g_multireplace.png)

## Consejos {#tips}

- Los reemplazos simples de Reemplazo múltiple no distinguen mayúsculas y minúsculas. La lista se vacía al cerrar la ventana.
- Para un solo reemplazo con más control (palabra completa, mayúsculas, alcance, texto o traducción), usa **Buscar › Reemplazar...** (<kbd>Ctrl+R</kbd>).
- Todo se puede deshacer con <kbd>Ctrl+Z</kbd>.

# Cómo revisar los metadatos de Dolby Vision con el vídeo {#dolby-vision-metadata}

Cuando una película etalonada se vuelve a editar, sus metadatos de Dolby Vision (el XML `DolbyLabsMDF`) tienen que seguir el nuevo montaje; si no, el color de un plano cambia unos fotogramas antes o después de tiempo. Tero muestra los planos del XML sobre el vídeo, encuentra los cortes fuera de lugar y los corrige fotograma a fotograma.

## Pasos {#steps}

1. Abre el XML con **Archivo › Abrir subtítulo...**. Cada plano pasa a ser una entrada (*Shot 1*, *Shot 2*...), y la velocidad de fotogramas se toma del XML.
2. Abre el vídeo nuevo (por ejemplo, el ProRes del nuevo montaje) con **Medio › Cargar medio...**.
3. Detecta los cortes del vídeo con **Medio › Cambios de plano...**, **Detectar** y **Aplicar** (ver [Cómo ajustar los subtítulos a los cambios de plano](#snap-to-shot-changes)).
4. Abre **Medio › Metadatos de Dolby Vision...**. Ajusta **Buscar hasta (fotogramas)** y haz clic en **Controlar**.
5. Tero lista cada corte del XML que está a unos fotogramas de un corte del vídeo, con la diferencia en fotogramas, además de los cortes sin un cambio de plano cerca y los cambios de plano sin corte. Haz doble clic en una línea para ir a ese fotograma y comparar.
6. Selecciona una línea y haz clic en **Desplaza el corte al cambio de plano** para corregirlo, o elimina o inserta fotogramas donde cambió el montaje.
7. Guarda con **Archivo › Guardar subtítulo** (<kbd>Ctrl+S</kbd>). El archivo sigue siendo un XML de Dolby Vision y solo cambian los tiempos.

![La ventana Metadatos de Dolby Vision: un corte del XML a un fotograma del corte del vídeo.](../images/dlg_dolbyvision.png)

## Conviene saber {#good-to-know}

- Si el vídeo no empieza en el primer plano, escribe en la ventana el código de tiempo de su primer fotograma y haz clic en **Colocar**.
- La lista puede mostrar avisos como pausas cortas o CPS, porque los planos no son subtítulos. Puedes ignorarlos.
- El [capítulo 12](#more-tools) describe todas las opciones de la ventana.

# Cómo recuperar tu trabajo después de un cierre inesperado {#recover-after-crash}

Tero guarda una copia de tus subtítulos cada pocos minutos. Si se cierra de golpe, o cierras un archivo sin guardar, puedes recuperar tu trabajo desde esas copias.

## Restaurar una copia {#restore-a-backup}

1. Abre Tero y elige **Archivo › Restaurar copia de seguridad...**.
2. La lista muestra cada copia con su **Fecha / Hora** y el **Nombre de archivo** del subtítulo. Selecciona la copia más reciente de tu archivo.
3. Haz clic en **Restaurar**. Las entradas se cargan en la lista.
4. Elige **Archivo › Guardar subtítulo como...** y guárdalo con su nombre y formato, porque la copia está guardada en el formato propio de Tero.

![Restaurar copia de seguridad lista las copias automáticas, de la más nueva a la más vieja.](../images/g_restore.png)

## Cada cuánto guarda Tero {#how-often-tero-saves}

- Por defecto cada 5 minutos, mientras la lista tenga entradas. Cámbialo en **Editar › Ajustes... › General › Copia de seguridad cada (minutos)**; 0 la desactiva.
- Las copias guardan el texto y los tiempos del subtítulo, no la columna Traducción, así que guarda tu traducción a menudo con **Archivo › Guardar traducción** (<kbd>Ctrl+Shift+S</kbd>).
- Se guardan en la carpeta `Backup` junto al programa Tero en Windows y Linux, y en `~/tero/Backup` en macOS. Desde ahí puedes borrar las copias viejas.

## Informar del fallo {#report-the-crash}

Tero escribe los detalles de un fallo en `TeroSubtitler-crash.log`, en tu carpeta temporal (`%TEMP%` en Windows, `/tmp` en Linux) o en `~/Library/Logs` en macOS. Adjunta ese archivo, y cuenta qué estabas haciendo, cuando informes del problema en [GitHub Issues](https://github.com/URUWorks/TeroSubtitler/issues).
