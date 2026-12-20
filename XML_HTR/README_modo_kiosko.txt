Scripts lanzadores en modo Kiosko (Windows, macOS y Linux)

Coloca el script correspondiente en la misma carpeta donde tengas guardado el archivo .html del editor (por ejemplo, editor_page_xml_htr-v8_5.html). Los tres scripts:

Detectan automáticamente el archivo .html del editor que esté en su misma carpeta (no hace falta editar rutas absolutas de usuario).
Buscan automáticamente Google Chrome, Chromium o Microsoft Edge (los navegadores compatibles con el auto-guardado directo en carpeta 
editor_page_xml_htr-v3.txt +1).

Usan un perfil dedicado (htr_kiosk_profile) para garantizar que el modo --kiosk se active aunque ya tengas otra ventana del navegador abierta y para conservar la última sesión y el tamaño de letra guardados 
editor_page_xml_htr-v8_3.txt
.
(Nota: Si en algún equipo el modo --kiosk puro restringe el diálogo del sistema al pulsar «Abrir carpeta», dentro de cada script tienes comentada la línea alternativa con --app=... --start-fullscreen, que oculta igualmente todas las barras del navegador pero manteniendo todos los diálogos del sistema).

Windows
Para lanzar el editor en modo kiosko hay que hacer doble clic en lanzar_editor_kiosko.bat. Para salir del modo kiosko hay que pulsar ALT+F4

MacOS
La primera vez hay que abrir Terminal y dar permiso de ejecución con: chmod +x lanzar_editor_kiosko.command. Después puede abrirse siempre con doble clic desde Finder. Para salir del modo kiosko hay que pulsar Cmd + Q)

Linux
Para lanzar el editor en modo kiosko hay que darle permisos de ejecución (chmod +x lanzar_editor_kiosko.sh). Para salir del modo kiosko hay que pulsar ALT+F4)