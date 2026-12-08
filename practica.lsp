; Per generar laberint: genera ("nom.txt") o genera-param ("nom.txt" files columnes). Per jugar: (explora "laberint.txt").
; Aspectes opcionals: genera-param (diferent nombre de files i columnes a 25*25), diferent mida del laberint dibuixat segons (s'adapta el tamany), es poden generar laberints no necessàriament quadrats, es poden fer laberints de mides superiors (no arriben a 50*50 per falta de pila, però devers 45*45 si)

;; ============================================================================
;; PARTE 1 - GENERACIÓN DE LABERINTOS
;; ============================================================================

;; ============================================================================
;; FUNCIONES AUXILIARES BÁSICAS
;; ============================================================================
(defun longitud (lista)
  "Calcula la longitud de una lista"
  (cond
    ((null lista) 0)
    (t (+ 1 (longitud (cdr lista))))))

(defun obtener-enesimo (n lista)
  "Obtiene el elemento n-ésimo de una lista"
  (cond
    ((null lista) nil)
    ((zerop n) (car lista))
    (t (obtener-enesimo (- n 1) (cdr lista)))))


(defun string-to-chars (str)
  "Convierte un string a lista de caracteres leyendo desde memoria"
  (let ((temp-file "temp_string.tmp"))
    ; Escribir el string a un archivo temporal
    (let ((fp-out (open temp-file :direction :output :if-exists :supersede)))
      (princ str fp-out)
      (close fp-out))
    ; Leer caracteres del archivo temporal
    (let ((fp-in (open temp-file :direction :input :if-does-not-exist nil)))
      (cond
        ((null fp-in) nil)
        (t (let ((chars (leer-todos-chars fp-in)))
             (close fp-in)
             chars))))))

(defun leer-todos-chars (fp)
  "Lee todos los caracteres de un archivo"
  (let ((char (read-char fp nil nil)))
    (cond
      ((null char) nil)
      (t (cons char (leer-todos-chars fp))))))

(defun open-from-chars (chars-list &rest keywords)
  "Abre un archivo usando lista de caracteres como nombre"
  (let ((temp-name "temp_filename.tmp"))
    ; Escribir nombre del archivo a archivo temporal
    (let ((fp-temp (open temp-name :direction :output :if-exists :supersede)))
      (escribir-chars-a-archivo chars-list fp-temp)
      (close fp-temp))
    ; Leer el nombre y usar para abrir el archivo real
    (let ((fp-temp-read (open temp-name :direction :input)))
      (let ((nombre-real (read fp-temp-read)))
        (close fp-temp-read)
        (apply #'open nombre-real keywords)))))

(defun escribir-chars-a-archivo (chars fp)
  "Escribe lista de caracteres a un archivo"
  (cond
    ((null chars) nil)
    (t (write-char (car chars) fp)
       (escribir-chars-a-archivo (cdr chars) fp))))


;; ============================================================================
;; FUNCIONES AUXILIARES BÁSICAS (DE FILAS Y CELDAS)
;; ============================================================================
(defun obtener-celda (laberinto fila columna)
  "Obtiene el valor de una celda del laberinto"
  (obtener-enesimo columna (obtener-enesimo fila laberinto)))

(defun establecer-celda (laberinto fila columna valor)
  "Establece un valor en una celda del laberinto"
  (establecer-celda-aux laberinto fila columna valor 0))
(defun establecer-celda-aux (laberinto fila-obj columna-obj valor fila-actual)
  "Función auxiliar para establecer celda"
  (cond
    ((null laberinto) nil)
    ((= fila-actual fila-obj)
     (cons (establecer-en-fila (car laberinto) columna-obj valor 0)
           (cdr laberinto)))
    (t (cons (car laberinto)
             (establecer-celda-aux (cdr laberinto) fila-obj columna-obj valor (+ fila-actual 1))))))

(defun establecer-en-fila (fila columna-obj valor columna-actual)
  "Establece un valor en una posición específica de la fila"
  (cond
    ((null fila) nil)
    ((= columna-actual columna-obj)
     (cons valor (cdr fila)))
    (t (cons (car fila)
             (establecer-en-fila (cdr fila) columna-obj valor (+ columna-actual 1))))))

;; ============================================================================
;; CREACIÓN INICIAL DEL LABERINTO
;; ============================================================================
; Crear matriz inicial con todas las celdas como 'pared
(defun crear-laberinto-inicial (filas columnas)
  "Crea una matriz de filas*columnas llena de paredes"
  (crear-filas filas columnas))

(defun crear-filas (filas columnas)
  "Crea las filas del laberinto recursivamente"
  (cond
    ((zerop filas) nil)
    (t (cons (crear-fila columnas) (crear-filas (- filas 1) columnas)))))

(defun crear-fila (columnas)
  "Crea una fila llena de paredes"
  (cond
    ((zerop columnas) nil)
    (t (cons 'pared (crear-fila (- columnas 1))))))

;; ============================================================================
;; FUNCIONES DE VECINOS Y VALIDACIONES
;; ============================================================================
(defun posicion-valida (fila columna filas columnas)
  "Verifica si una posición está dentro de los límites del laberinto"
  (and (>= fila 0) (< fila filas) (>= columna 0) (< columna columnas)))

(defun obtener-vecinos (fila columna filas columnas)
  "Obtiene lista de posiciones vecinas válidas a una celda"
  (filtrar-vecinos-validos
    (list (list (- fila 1) columna)    ; arriba
          (list (+ fila 1) columna)    ; abajo
          (list fila (- columna 1))    ; izquierda
          (list fila (+ columna 1)))   ; derecha
    filas columnas))

(defun filtrar-vecinos-validos (vecinos filas columnas)
  "Filtra vecinos que están dentro de los límites"
  (cond
    ((null vecinos) nil)
    ((posicion-valida (caar vecinos) (cadar vecinos) filas columnas)
     (cons (car vecinos) (filtrar-vecinos-validos (cdr vecinos) filas columnas)))
    (t (filtrar-vecinos-validos (cdr vecinos) filas columnas))))

(defun es-borde (fila columna filas columnas)
  "Verifica si una posición está en el borde del laberinto"
  (or (= fila 0) (= fila (- filas 1)) (= columna 0) (= columna (- columnas 1))))


;; ============================================================================
;; FUNCIONES DE CONTAR Y FILTRADO PARA EL DFS
;; ============================================================================

(defun contar-vecinos-camino (laberinto fila columna filas columnas)
  "Cuenta cuántos vecinos son camino o entrada"
  (let ((vecinos (obtener-vecinos fila columna filas columnas)))
    (contar-caminos-en-lista laberinto vecinos)))

(defun contar-caminos-en-lista (laberinto vecinos)
  "Cuenta caminos en lista de vecinos"
  (cond
    ((null vecinos) 0)
    (t (let ((valor (obtener-celda laberinto (caar vecinos) (cadar vecinos))))
         (+ (cond
              ((or (eq valor 'camino) (eq valor 'entrada)) 1)
              (t 0))
            (contar-caminos-en-lista laberinto (cdr vecinos)))))))

(defun filtrar-vecinos-dfs (laberinto vecinos filas columnas)
  "Filtra vecinos que pueden ser convertidos en camino, excluyendo bordes"
  (cond
    ((null vecinos) nil)
    (t (let* ((pos (car vecinos))
              (fila (car pos))
              (columna (cadr pos))
              (valor (obtener-celda laberinto fila columna)))
         (cond
           ((and (eq valor 'pared)
                 (not (es-borde fila columna filas columnas))
                 (<= (contar-vecinos-camino laberinto fila columna filas columnas) 1))
            (cons pos (filtrar-vecinos-dfs laberinto (cdr vecinos) filas columnas)))
           (t (filtrar-vecinos-dfs laberinto (cdr vecinos) filas columnas)))))))

;; ============================================================================
;; SELECCIÓN ALEATORIA
;; ============================================================================
(defun seleccionar-aleatorio (lista)
  "Selecciona un elemento aleatorio de la lista"
  (cond
    ((null lista) nil)
    (t (obtener-enesimo (random (longitud lista)) lista))))


;; ============================================================================
;; FUNCIONES PRINCIPALES DE GENERACIÓN DE LABERINTO
;; ============================================================================
(defun genera (nombre-fichero)
  "Genera un laberinto aleatorio de 25x25 y lo guarda en el archivo especificado"
  (let* ((filas 25)
         (columnas 25)
         (laberinto (crear-laberinto-inicial filas columnas))
         (laberinto-dfs (generar-dfs laberinto filas columnas))
         (laberinto-final (colocar-salida laberinto-dfs filas columnas)))
    (escribir-laberinto laberinto-final nombre-fichero filas columnas)))

;; Función adicional para generar laberinto con parámetros, mínimo 25x25
(defun genera-param (nombre-fichero filas columnas)
  "Genera un laberinto aleatorio (de tamaño mínimo 25x25) y lo guarda en el archivo especificado"
  (cond
    ((or (< filas 25) (< columnas 25))                  ; Modificar esto si se quieren hacer laberintos más pequeños
     (princ "Error: El tamaño mínimo es 25x25."))
    (t
     (let* ((laberinto (crear-laberinto-inicial filas columnas))
            (laberinto-dfs (generar-dfs laberinto filas columnas))
            (laberinto-final (colocar-salida laberinto-dfs filas columnas)))
       (escribir-laberinto laberinto-final nombre-fichero filas columnas)))))

;; Algoritmo DFS principal
; 1. Se parte de una matriz inicial, con todas las celdas con el valor 'pared.
; 2. Se obtiene aleatoriamente la celda de entrada (que no está en el borde), se cambia su valor a 'entrada y se convierte en la celda actual.
; 3. Mientras sea posible:
;    a) Se elige aleatoriamente una celda adyacente (vecina ortogonal) a la celda actual.
;    b) Si la celda elegida es 'pared y, de sus celdas vecinas, el único 'camino (o 'entrada) es la celda actual, entonces:
;       - Se cambia su valor a 'camino.
;       - Se convierte en la nueva celda actual y se repite el proceso desde ahí (recursivamente).
;    c) Si no hay vecinos válidos, se termina la rama y se retrocede.
; 4. El proceso termina cuando no quedan celdas adyacentes que cumplan las condiciones para ninguna rama.
; 5. Finalmente, se selecciona aleatoriamente una celda marcada como 'camino (que no esté en el borde) y se marca como 'salida del laberinto.
(defun generar-dfs (laberinto filas columnas)
  "Genera el laberinto usando DFS, asegurando entrada no en borde"
  (let* ((fila-entrada (+ 1 (random (- filas 2))))
         (columna-entrada (+ 1 (random (- columnas 2))))
         (laberinto-con-entrada (establecer-celda laberinto fila-entrada columna-entrada 'entrada)))
    (dfs-recursivo laberinto-con-entrada fila-entrada columna-entrada filas columnas)))
(defun dfs-recursivo (laberinto fila-actual columna-actual filas columnas)
  "Implementación recursiva del DFS"
  (let* ((vecinos (obtener-vecinos fila-actual columna-actual filas columnas))
         (vecinos-validos (filtrar-vecinos-dfs laberinto vecinos filas columnas))
         (siguiente (seleccionar-aleatorio vecinos-validos)))
    (cond
      ((null siguiente) laberinto)
      (t (let* ((nueva-fila (car siguiente))
                (nueva-columna (cadr siguiente))
                (nuevo-laberinto (establecer-celda laberinto nueva-fila nueva-columna 'camino)))
           (dfs-recursivo 
             (dfs-recursivo nuevo-laberinto nueva-fila nueva-columna filas columnas)
             fila-actual columna-actual filas columnas))))))

;; ============================================================================
;; FUNCIONES DE OBTENCIÓN Y COLOCACIÓN DE ENTRADA/SALIDA
;; ============================================================================
(defun obtener-celdas-camino (laberinto filas columnas)
  "Obtiene lista de todas las posiciones que son camino"
  (obtener-celdas-camino-aux laberinto 0 0 filas columnas))

; Función auxiliar  que recorre toda la matriz del laberinto.
; Va fila por fila y columna por columna, comprobando si la celda es 'camino
; y no está en el borde. Si cumple, añade la posición a la lista resultado.
(defun obtener-celdas-camino-aux (laberinto fila columna filas columnas)
  "Función auxiliar para obtener celdas de camino, excluyendo bordes"
  (cond
    ((>= fila filas) nil)
    ((>= columna columnas) 
     (obtener-celdas-camino-aux laberinto (+ fila 1) 0 filas columnas))
    ((and (eq (obtener-celda laberinto fila columna) 'camino)
          (not (es-borde fila columna filas columnas)))
     (cons (list fila columna)
           (obtener-celdas-camino-aux laberinto fila (+ columna 1) filas columnas)))
    (t (obtener-celdas-camino-aux laberinto fila (+ columna 1) filas columnas))))

; Selecciona aleatoriamente una celda de camino (no borde) y la marca como 'salida.
; Si no hay ninguna celda válida, devuelve el laberinto sin cambios.
(defun colocar-salida (laberinto filas columnas)
  "Coloca la salida en una celda de camino aleatoria"
  (let* ((celdas-camino (obtener-celdas-camino laberinto filas columnas))
         (salida-pos (seleccionar-aleatorio celdas-camino)))
    (cond
      ((null salida-pos) laberinto)
      (t (establecer-celda laberinto (car salida-pos) (cadr salida-pos) 'salida)))))


;; ============================================================================
;; FUNCIONES DE ESCRITURA Y VISUALIZACIÓN
;; ============================================================================
(defun simbolo-a-char (simbolo)
  "Convierte símbolo del laberinto a carácter"
  (cond
    ((eq simbolo 'pared) #\#)
    ((eq simbolo 'camino) #\.)
    ((eq simbolo 'entrada) #\e)
    ((eq simbolo 'salida) #\s)
    (t #\#)))

(defun escribir-laberinto (laberinto nombre-fichero filas columnas)
  "Escribe el laberinto en un archivo de texto"
  (let ((fp (open nombre-fichero :direction :output :if-exists :supersede))) ; Si ya existe se sustituye
    (escribir-filas-laberinto laberinto fp)
    (close fp)
    (princ "Laberinto generado en: ")
    (princ nombre-fichero)
    (terpri)))

(defun escribir-filas-laberinto (laberinto fp)
  "Escribe todas las filas del laberinto"
  (cond
    ((null laberinto) nil)
    (t (escribir-fila-laberinto (car laberinto) fp)
       (write-char #\newline fp)
       (escribir-filas-laberinto (cdr laberinto) fp))))

(defun escribir-fila-laberinto (fila fp)
  "Escribe una fila del laberinto"
  (cond
    ((null fila) nil)
    (t (write-char (simbolo-a-char (car fila)) fp)
       (escribir-fila-laberinto (cdr fila) fp))))






;; ============================================================================
;; PARTE 2 - JUEGO
;; ============================================================================

;; ============================================================================
;; MANEJO DE ARCHIVOS Y CARGA DE LABERINTOS
;; ============================================================================
(defun char-a-simbolo (char)
  "Convierte carácter del archivo a símbolo del laberinto"
  (cond
    ((equal char #\#) 'pared)
    ((equal char #\.) 'camino)
    ((equal char #\e) 'entrada)
    ((equal char #\s) 'salida)
    (t 'pared)))

(defun leer-linea (fp)
  "Lee una línea completa del archivo"
  (leer-chars-hasta-newline fp))

(defun leer-chars-hasta-newline (fp)
  "Lee caracteres hasta encontrar newline"
  (let ((char (read-char fp nil nil)))
    (cond
      ((null char) nil)
      ((equal char #\newline) nil)
      (t (cons char (leer-chars-hasta-newline fp))))))

(defun convertir-linea (linea-chars)
  "Convierte una línea de caracteres a símbolos"
  (cond
    ((null linea-chars) nil)
    (t (cons (char-a-simbolo (car linea-chars))
             (convertir-linea (cdr linea-chars))))))

(defun leer-laberinto-completo (fp)
  "Lee el laberinto completo del archivo"
  (let ((linea (leer-linea fp)))
    (cond
      ((null linea) nil)
      (t (cons (convertir-linea linea)
               (leer-laberinto-completo fp))))))

(defun cargar-laberinto (nombre-fichero)
  "Carga un laberinto desde un archivo"
  (let ((fp (open nombre-fichero :direction :input)))
    (cond
      ((null fp) 
       (princ "Error: No se pudo abrir el archivo")
       (terpri)
       nil)
      (t (let ((laberinto (leer-laberinto-completo fp)))
           (close fp)
           laberinto)))))

;; ============================================================================
;; BÚSQUEDA DE POSICIONES
;; ============================================================================
(defun buscar-posicion (laberinto simbolo)
  "Busca la posición (fila, columna) de un símbolo específico en el laberinto"
  (buscar-posicion-aux laberinto simbolo 0 0))

; Función auxiliar: recorre las filas y columnas del laberinto, incrementando los contadores.
(defun buscar-posicion-aux (laberinto simbolo fila columna)
  "Función auxiliar para buscar posición"
  (cond
    ((null laberinto) nil)
    ((null (car laberinto))
     (buscar-posicion-aux (cdr laberinto) simbolo (+ fila 1) 0))
    ((eq (caar laberinto) simbolo)
     (list fila columna))
    (t (let ((resultado (buscar-en-fila (car laberinto) simbolo fila 0)))
         (cond
           (resultado resultado)
           (t (buscar-posicion-aux (cdr laberinto) simbolo (+ fila 1) 0)))))))

; Busca el símbolo en una fila concreta, devolviendo la posición si lo encuentra.
(defun buscar-en-fila (fila simbolo fila-num columna)
  "Busca símbolo en una fila específica"
  (cond
    ((null fila) nil) 
    ((eq (car fila) simbolo)
     (list fila-num columna))
    (t (buscar-en-fila (cdr fila) simbolo fila-num (+ columna 1)))))

;; ============================================================================
;; DIBUJO Y RENDERIZADO
;; ============================================================================

;; Constantes y utilidades de dibujo
; NOTA: Usamos una función que devuelve un número por tal de no usar setq y tener algo semejante a una variable estática por facilidad
(defun margen-x () 20)
(defun margen-y () 20)
(defun offset-x () (margen-x))
(defun offset-y () (margen-y))

(defun calcular-tamaño-celda (laberinto)
  "Calcula el tamaño óptimo de celda según las dimensiones del laberinto"
  (let* ((filas (longitud laberinto))
         (columnas (longitud (car laberinto)))
         (ancho-total 640) ; ancho ventana XLISP-PLUS: 640
         (alto-total 375)  ; alto ventana XLISP-PLUS: 375
         (ancho-disponible (- ancho-total (* 2 (margen-x))))
         (alto-disponible (- alto-total (* 2 (margen-y))))
         (tamaño-ancho (floor (/ ancho-disponible columnas)))
         (tamaño-alto (floor (/ alto-disponible filas))))
    (min tamaño-ancho tamaño-alto 20)))


;; Dibujo de celdas y jugador
(defun dibujar-borde-laberinto (laberinto tamaño-celda)
  "Dibuja un pequeño borde naranja alrededor del laberinto"
  (let* ((filas (longitud laberinto))
         (columnas (longitud (car laberinto)))
         (ancho-total (* columnas tamaño-celda))
         (alto-total (* filas tamaño-celda))
         (x-inicio (- (offset-x) 2))
         (y-inicio (- (offset-y) 2))
         (x-fin (+ (offset-x) ancho-total 1))
         (y-fin (+ (offset-y) alto-total 1)))
    (color 255 140 0)  ; Naranja
    ; Borde superior
    (move x-inicio y-inicio)
    (draw x-fin y-inicio)
    ; Borde inferior
    (move x-inicio y-fin)
    (draw x-fin y-fin)
    ; Borde izquierdo
    (move x-inicio y-inicio)
    (draw x-inicio y-fin)
    ; Borde derecho
    (move x-fin y-inicio)
    (draw x-fin y-fin)))

; Dibujar una celda individual
(defun dibujar-celda (simbolo x y tamaño-celda)
  "Dibuja una celda del laberinto en la posición especificada"
  (let ((pixel-x (+ (offset-x) (* x tamaño-celda)))
        (pixel-y (+ (offset-y) (* y tamaño-celda))))
    (cond
      ((eq simbolo 'pared)
       (color 0 0 0)  ; Negro para paredes
       (dibujar-rectangulo pixel-x pixel-y tamaño-celda tamaño-celda))
      ((eq simbolo 'camino)
       (color 255 255 255)  ; Blanco para caminos
       (dibujar-rectangulo pixel-x pixel-y tamaño-celda tamaño-celda))
      ((eq simbolo 'entrada)
       (color 0 0 255)  ; Azul para entrada
       (dibujar-rectangulo pixel-x pixel-y tamaño-celda tamaño-celda))
      ((eq simbolo 'salida)
       (color 255 0 0)  ; Rojo para salida
       (dibujar-rectangulo pixel-x pixel-y tamaño-celda tamaño-celda)))))

(defun dibujar-rectangulo (x y ancho alto)
  "Dibuja un rectángulo relleno"
  (dibujar-lineas-rectangulo x y ancho alto 0))

(defun dibujar-lineas-rectangulo (x y ancho alto linea-actual)
  "Dibuja líneas horizontales para formar un rectángulo"
  (cond
    ((>= linea-actual alto) nil)
    (t (move x (+ y linea-actual))
       (draw (+ x ancho) (+ y linea-actual))
       (dibujar-lineas-rectangulo x y ancho alto (+ linea-actual 1)))))

(defun dibujar-jugador (fila columna tamaño-celda)
  "Dibuja al jugador en verde"
  (let ((pixel-x (+ (offset-x) (* columna tamaño-celda) 2))
        (pixel-y (+ (offset-y) (* fila tamaño-celda) 2)))
    (color 0 255 0)
    (dibujar-rectangulo pixel-x pixel-y (- tamaño-celda 4) (- tamaño-celda 4))))


;; Dibujo de laberinto completo
(defun dibujar-laberinto (laberinto)
  "Dibuja todo el laberinto con borde y tamaño adaptativo"
  (cls)
  (let ((tamaño-celda (calcular-tamaño-celda laberinto)))
    ; Dibujamos el borde primero
    (dibujar-borde-laberinto laberinto tamaño-celda)
    ; Luego dibujamos el contenido
    (dibujar-filas laberinto 0 tamaño-celda)))

(defun dibujar-filas (laberinto fila tamaño-celda)
  "Dibuja todas las filas del laberinto"
  (cond
    ((null laberinto) nil)
    (t (dibujar-fila (car laberinto) fila 0 tamaño-celda)
       (dibujar-filas (cdr laberinto) (+ fila 1) tamaño-celda))))

(defun dibujar-fila (fila fila-num columna tamaño-celda)
  "Dibuja una fila completa"
  (cond
    ((null fila) nil)
    (t (dibujar-celda (car fila) columna fila-num tamaño-celda)
       (dibujar-fila (cdr fila) fila-num (+ columna 1) tamaño-celda))))

;; ============================================================================
;; CONTROL Y MOVIMIENTO DEL JUGADOR
;; ============================================================================
(defun es-tecla-movimiento (tecla)
  "Verifica si la tecla presionada es de movimiento"
  (or (= tecla 65) (= tecla 97) (= tecla 331)    ; A, a, ←
      (= tecla 68) (= tecla 100) (= tecla 333)   ; D, d, →
      (= tecla 87) (= tecla 119) (= tecla 328)   ; W, w, ↑
      (= tecla 83) (= tecla 115) (= tecla 336))) ; S, s, ↓

(defun obtener-direccion (tecla)
  "Obtiene la dirección de movimiento según la tecla"
  (cond
    ((or (= tecla 65) (= tecla 97) (= tecla 331)) 'izquierda)
    ((or (= tecla 68) (= tecla 100) (= tecla 333)) 'derecha)
    ((or (= tecla 87) (= tecla 119) (= tecla 328)) 'arriba)
    ((or (= tecla 83) (= tecla 115) (= tecla 336)) 'abajo)
    (t nil)))


(defun calcular-nueva-posicion (fila columna direccion)
  "Calcula la nueva posición según la dirección"
  (cond
    ; Teniendo en cuenta hacia que Y se dibuja hacia abajo
    ((eq direccion 'arriba) (list (+ fila 1) columna))    
    ((eq direccion 'abajo) (list (- fila 1) columna))     
    ((eq direccion 'izquierda) (list fila (- columna 1)))
    ((eq direccion 'derecha) (list fila (+ columna 1)))
    (t (list fila columna))))

(defun movimiento-valido (laberinto nueva-fila nueva-columna)
  "Verifica si el movimiento es válido"
  (let ((filas (longitud laberinto))
        (columnas (longitud (car laberinto))))
    (cond
      ((or (< nueva-fila 0) (>= nueva-fila filas)) nil)
      ((or (< nueva-columna 0) (>= nueva-columna columnas)) nil)
      (t (let ((celda (obtener-celda laberinto nueva-fila nueva-columna)))
           (not (eq celda 'pared)))))))

;; ============================================================================
;; CLASIFICACIÓN Y RECORDS
;; ============================================================================
(defun obtener-archivo-clasificacion (nombre-laberinto)
  "Obtiene el nombre del archivo de clasificación como lista de caracteres"
  (let ((chars-nombre (string-to-chars nombre-laberinto)))
    (append (reverse (cdr (reverse chars-nombre)))
            '(#\_ #\c #\l #\a #\s #\i #\f #\. #\t #\x #\t))))


;; Leer clasificación existente
(defun leer-clasificacion (archivo-clasificacion-chars)
  "Lee la clasificación existente del archivo (recibe lista de chars)"
  (let ((fp (open-from-chars archivo-clasificacion-chars :direction :input :if-does-not-exist nil)))
    (cond
      ((null fp) nil)
      (t (let ((clasificacion (leer-records-clasificacion fp)))
           (close fp)
           clasificacion)))))

(defun leer-records-clasificacion (fp)
  "Lee todos los records de clasificación"
  (let ((record (read fp nil nil)))
    (cond
      ((null record) nil)
      (t (cons record (leer-records-clasificacion fp))))))

;; Insertar nuevo record en clasificación
(defun insertar-record (clasificacion nombre pasos)
  "Inserta un nuevo record en la clasificación"
  (insertar-ordenado clasificacion (list nombre pasos)))

(defun insertar-ordenado (lista nuevo-record)
  "Inserta record manteniendo orden por pasos"
  (cond
    ((null lista) (list nuevo-record))
    ((< (cadr nuevo-record) (cadar lista))
     (cons nuevo-record lista))
    (t (cons (car lista) (insertar-ordenado (cdr lista) nuevo-record)))))

(defun mantener-top10 (clasificacion)
  "Mantiene solo los 10 mejores records"
  (mantener-primeros-n clasificacion 10))

(defun mantener-primeros-n (lista n)
  "Mantiene los primeros n elementos de la lista"
  (cond
    ((or (null lista) (zerop n)) nil)
    (t (cons (car lista) (mantener-primeros-n (cdr lista) (- n 1))))))

(defun guardar-clasificacion (clasificacion archivo-clasificacion-chars)
  "Guarda la clasificación en el archivo (recibe lista de chars)"
  (let ((fp (open-from-chars archivo-clasificacion-chars :direction :output :if-exists :supersede)))
    (escribir-records-clasificacion clasificacion fp)
    (close fp)))

(defun escribir-records-clasificacion (records fp)
  "Escribe todos los records en el archivo"
  (cond
    ((null records) nil)
    (t (prin1 (car records) fp)
       (terpri fp)
       (escribir-records-clasificacion (cdr records) fp))))

(defun mostrar-clasificacion (clasificacion)
  "Muestra la clasificación en pantalla"
  (goto-xy 5 20)
  (princ "=== TOP 10 CLASIFICACION ===")
  (terpri)
  (mostrar-records clasificacion 1))

(defun mostrar-records (records posicion)
  "Muestra los records numerados"
  (cond
    ((or (null records) (> posicion 10)) nil)
    (t (princ posicion)
       (princ ". ")
       (princ (caar records))
       (princ " - ")
       (princ (cadar records))
       (princ " pasos")
       (terpri)
       (mostrar-records (cdr records) (+ posicion 1)))))

;; ============================================================================
;; LÓGICA PRINCIPAL DEL JUEGO (EXPLORACIÓN)
;; ============================================================================

;; Estado del juego
(defun crear-estado (laberinto fila-jugador columna-jugador pasos fila-salida columna-salida)
  "Crea un estado del juego"
  (list laberinto fila-jugador columna-jugador pasos fila-salida columna-salida))

; Para facilitar la lectura, sencillamente devuelven cars y cdr según pertoque
(defun obtener-laberinto-estado (estado) (car estado))
(defun obtener-fila-jugador (estado) (cadr estado))
(defun obtener-columna-jugador (estado) (caddr estado))
(defun obtener-pasos (estado) (cadddr estado))
(defun obtener-fila-salida (estado) (car (cddddr estado)))
(defun obtener-columna-salida (estado) (cadr (cddddr estado)))

;; Bucle principal y procesamiento
(defun bucle-exploracion (estado nombre-fichero)
  "Bucle principal de la exploración"
  (let ((laberinto (obtener-laberinto-estado estado))
        (fila-jugador (obtener-fila-jugador estado))
        (columna-jugador (obtener-columna-jugador estado))
        (pasos (obtener-pasos estado))
        (fila-salida (obtener-fila-salida estado))
        (columna-salida (obtener-columna-salida estado))
        (tamaño-celda (calcular-tamaño-celda (obtener-laberinto-estado estado))))
    
    ;Dibujar estado actual
    (dibujar-laberinto laberinto)
    (dibujar-jugador fila-jugador columna-jugador tamaño-celda)
    
    ; Verificar si hemos llegado a la salida
    (cond
      ((and (= fila-jugador fila-salida) (= columna-jugador columna-salida))
       (finalizar-juego nombre-fichero pasos))
      (t (let ((tecla (get-key)))
           (cond
             ((= tecla 27) ; ESC
              (goto-xy 2 5)
              (princ "Juego terminado")
              (terpri))
             ((es-tecla-movimiento tecla)
              (procesar-movimiento estado tecla nombre-fichero))
             (t (bucle-exploracion estado nombre-fichero))))))))

;; Procesar movimiento del jugador
(defun procesar-movimiento (estado tecla nombre-fichero)
  "Procesa el movimiento del jugador"
  (let* ((direccion (obtener-direccion tecla))
         (fila-actual (obtener-fila-jugador estado))
         (columna-actual (obtener-columna-jugador estado))
         (nueva-pos (calcular-nueva-posicion fila-actual columna-actual direccion))
         (nueva-fila (car nueva-pos))
         (nueva-columna (cadr nueva-pos))
         (laberinto (obtener-laberinto-estado estado)))
    
    (cond
      ((movimiento-valido laberinto nueva-fila nueva-columna)
       (let ((nuevo-estado (crear-estado 
                            laberinto 
                            nueva-fila 
                            nueva-columna 
                            (+ (obtener-pasos estado) 1)
                            (obtener-fila-salida estado)
                            (obtener-columna-salida estado))))
         (bucle-exploracion nuevo-estado nombre-fichero)))
      (t (bucle-exploracion estado nombre-fichero)))))

;; Finalizar juego y actualizar clasificación
(defun finalizar-juego (nombre-fichero pasos)
  "Finaliza el juego y actualiza la clasificación"
  (goto-xy 2 5)
  (princ "¡FELICIDADES! Has alcanzado la salida en ")
  (princ pasos)
  (princ " pasos")
  (terpri)
  
  (goto-xy 2 7)  
  (princ "Introduce tu nombre: ")
  (let* ((nombre (read))
         (archivo-clasif-chars (obtener-archivo-clasificacion nombre-fichero))
         (clasificacion-actual (leer-clasificacion archivo-clasif-chars))
         (nueva-clasificacion (mantener-top10 
                               (insertar-record clasificacion-actual nombre pasos))))
    
    (guardar-clasificacion nueva-clasificacion archivo-clasif-chars)
    (mostrar-clasificacion nueva-clasificacion)))

;; Función principal de exploración, por donde se empieza a jugar
(defun explora (nombre-fichero)
  "Función principal para explorar un laberinto"
  (let ((laberinto (cargar-laberinto nombre-fichero)))
    (cond
      ((null laberinto)
       (princ "Error: No se pudo cargar el laberinto")
       (terpri))
      (t (let ((pos-entrada (buscar-posicion laberinto 'entrada))
               (pos-salida (buscar-posicion laberinto 'salida)))
           (cond
             ((or (null pos-entrada) (null pos-salida))
              (princ "Error: Laberinto sin entrada o salida válida")
              (terpri))
             (t (let ((estado-inicial (crear-estado 
                                       laberinto
                                       (car pos-entrada)
                                       (cadr pos-entrada)
                                       0
                                       (car pos-salida)
                                       (cadr pos-salida))))
                  (bucle-exploracion estado-inicial nombre-fichero)))))))))
