-----------------------------------------------------------------------------------------
% INSTRUCCIONES DE USO:
%
% Predicado principal:
%   nonograma(RestriccionesFilas, RestriccionesColumnas, Casillas)
%
%   - RestriccionesFilas (ENTRADA 1): lista de listas donde se poner las restricciones de las filas
%   - RestriccionesColumnas (ENTRADA 2): igual a RestriccionesFilas pero con las restricciones de columnas
%   - Casillas (SALIDA 1): matriz resultante de 0s (huecos libres) y 1s (huecos rellenados) que cumple 
%   con las restricciones y por tanto es solución al nanograma.
%
% Ejemplo de uso:
% ?- nonograma( [[5], [], [2, 1], [1], [1, 2]], [[1, 1], [1, 1], [1, 1, 1], [1, 2], [1, 1]], Caselles).
% Caselles = [[1, 1, 1, 1, 1], [0, 0, 0, 0, 0], [0, 1, 1, 0, 1], [0, 0, 0, 1, 0], [1, 0, 1, 1, 0]]
%
% -----------------------------------------------------------------------------------------
% FUNCIONALIDADES OPCIONALES INCLUIDAS:
%   1. Se permiten nonogramas rectangulares NxM.
%   2. Generación aleatoria de nonogramas: 
%       genera_nonograma(N, M, RestriccionesFilas, RestriccionesColumnas, Casillas).
%       -> Genera una matriz aleatoria de NxM (filas X columnas) y calcula automáticamente las restricciones de filas y columnas.
%
% -----------------------------------------------------------------------------------------
% IMPLEMENTACIÓN / DISEÑO:
%
% Para realizar y implementar la práctica, hemos seguido las siguientes ideas: 
%   - El nonograma se solucoiona cuando las diferentes condiciones se cumplen
%   - Para encontrar las condiciones que cumplen las restricciones que definen el nonograma,
%     generamos todas las posibles configuraciones de filas/columnas usando backtracking
%     hasta encontrar los adecuados que resuelven todo.
%
% Para la implementación, hay diferentes funciones importantes a destacar:
%   - Generación de la matriz inicial -> crear_matriz()
%   - Verificación del cumplimiento de restricciones -> verificar_filas()
%   - Generación de filas que cumplan con secuencias de bloques -> generar_con_restricciones()
%   - Manejo de bloques de unos y espacios -> poner_unos() saltar_espacios(), continuar_generacion()
%   - Transposición de matrices para validar columnas -> transponer(), transponer_aux(), primera_columna()
%
%   - Generación aleatoria de nonogramas -> genera_nonograma(), matriz_aleatoria(), restricciones_matriz() ,
%   restricciones_fila(), contar_unos()
%   Lu implementación/diseño del generador aleatorio de nanogramas se explica en más detalle en los diferentes 
%   comentarios de las diferentes funciones, pero en resumen la lógica seguida es:
%   1. Generamos las casillas finales aleatoriamente (qué quedará ocpuado, 1s, y qué vació, 0s)
%   2. A partir del resultado que hempos generado aleatoriamente, buscaremos qué restricciones de filas/columnas
%   lo generan
%   3. Así, habremos generado un nnonograma solucionable con unas restricciones conretas.
%
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

% Predicado principal: si las restricciones de filas y columnas son válidas, entonces se puede resolver el nonograma
nonograma(RestriccionesFilas, RestriccionesColumnas, Casillas) :-
    length(RestriccionesFilas, N), % 1. Obtenemos el número de filas y lo asignamos a N
    length(RestriccionesColumnas, M), % 2. Obtenemos el número de columnas y lo asignamos a M
    crear_matriz(N, M, Casillas), % 3. Creamos una matriz de NxM elementos
    verificar_filas(RestriccionesFilas, Casillas), % 4. Verificamos que las filas cumplan con sus restricciones
    transponer(Casillas, Columnas), % 5. Transponemos la matriz para obtener las columnas. Esto es necesario para el siguiente paso, donde verificaremos las columnas.
    verificar_filas(RestriccionesColumnas, Columnas). % 6. Verificamos que las columnas cumplan con sus restricciones

% Verifica cada fila contra sus restricciones
verificar_filas([], []). %Caso base: si no hay restricciones, no hay filas que verificar
verificar_filas([Restriccion|RestoRestricciones], [Fila|RestoFilas]) :- % Caso recursivo: comprobar si la primera fila cumple con su restricción, dejamos el resto de las filas para verificar después
    generar_con_restricciones(Restriccion, Fila), 
    verificar_filas(RestoRestricciones, RestoFilas). 

% Crea una matriz de NxM elementos, siendo -> N: número de filas | M: número de columnas
crear_matriz(0, _, []). % Caso base: si N es 0, la matriz está vacía
crear_matriz(N, M, [Fila|Resto]) :- % Caso recursivo: crear una fila y continuar con el resto
    N > 0,
    length(Fila, M), 
    N1 is N - 1,
    crear_matriz(N1, M, Resto).

% Transpone una matriz
transponer([], []).
transponer([Fila|Filas], Transpuesta) :-
    transponer_aux(Fila, [Fila|Filas], Transpuesta).
    
% Las columnas sacadas se añade al tercer parámetro y se llama recursivamente para procesar el resto de la matriz.
% Acaba cuando en el primer parámetro (la lista de fila que pasó transponer a transponer_aux) no queda más elemento, 
% significa que ya hemos conseguidos todas las columnas. 
transponer_aux([], _, []). 
transponer_aux([_|RestoElementos], Matriz, [Columna|RestoColumnas]) :-
    primera_columna(Matriz, Columna, MatrizRestante),
    transponer_aux(RestoElementos, MatrizRestante, RestoColumnas).
    
% Coge el primer elemento de una fila (el primer parámetro) y lo coloca en la lista (el segundo parámetro), luego 
% llama recursivamente para procesar el resto de la matriz mientras que en el tercer parámetro va dejando la matriz restante.
primera_columna([], [], []).
primera_columna([[X|Xs]|Resto], [X|Ys], [Xs|Zs]) :-
    primera_columna(Resto, Ys, Zs).

% Genera una fila válida a partir de las restricciones
generar_con_restricciones([], []). % Caso base 1: si no hay restricciones, y la fila está vacía, entonces es válida
generar_con_restricciones([], [0|Resto]) :- % Caso base 2: si no hay restricciones, entonces la fila será válida si está llena de ceros
    generar_con_restricciones([], Resto). 
generar_con_restricciones([NumUnos|RestoUnos], Lista) :- % Caso recursivo: si hay restricciones,
    saltar_espacios(Lista, ListaSinCeros), 
    poner_unos(NumUnos, ListaSinCeros, RestoLista1), 
    continuar_generacion(RestoUnos, RestoLista1, Siguiente), 
    generar_con_restricciones(RestoUnos, Siguiente).

% Si hay mas restricciones, continuamos generando la lista, dejando los espacios vacíos (ceros) entre los unos
% El primer parametro es la lista de restricciones que quedan para procesar, el segundo es la parte de la lista que se quedó tras construir el bloque de unos (1) anterior. 
% Si hay que poner más bloques de unos(1), añadir un 0 entre ellos, el tercer parámetro es la sublista que queda para continuar la generación.
continuar_generacion([], Lista, Lista). % Caso base: si no hay más restricciones, devolvemos la lista tal cual
continuar_generacion([_|_], [0|Siguiente], Siguiente). % Caso recursivo: si hay más restricciones, colocamos un 0 en la lista y continuamos con el resto de la lista

% Omite ceros iniciales (espacios vacíos)
saltar_espacios([0|Resto], Resultado) :- % Si el primer elemento es un 0, lo saltamos y continuamos con el resto de la lista
    saltar_espacios(Resto, Resultado). 
saltar_espacios(Lista, Lista). % Si el primer elemento no es un 0, entonces no hay más espacios que saltar, por lo tanto devolvemos la lista tal cual

% Poner la cantidad indicada de unos (1)
% A medida que se contruye el bloque de unos(1), se va reduciendo el tamaño del bloque a construir (N).
% Si N es 0, significa que ya no queda más 1 a poner y se devuelve lo que queda de lista al tercer parámetro.
poner_unos(0, Lista, Lista). % Caso base: si no hay más unos que poner, devolvemos la lista tal cual
poner_unos(N, [1|Resto], Resultado) :- % Caso recursivo: si hay unos que poner, colocamos un 1 en la lista y continuamos con el resto
    N > 0, 
    N1 is N - 1, 
    poner_unos(N1, Resto, Resultado). 

% Obtiene la longitud de una lista (usamos length, pero podríamos usar esto también)
%longitud([], 0). % Caso base: la lista vacía tiene longitud 0
%longitud([_|Resto], N) :- % Caso recursivo: contamos un elemento y continuamos con el resto
%    longitud(Resto, N1),
%    N is N1 + 1.



%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
% -------------------------------- GENERACIÓN ALEATORIA DE NONOGRAMAS --------------------------------
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%

% Predicado principal para generar un nonograma aleatorio
% Genera un nonograma aleatorio de tamaño N×M (N=filas,M=columnas)
% Es decir, calcula las restricciones de filas y columnas a partir de una matriz aleatoria de 0s y 1s
genera_nonograma(N, M, RestriccionesFilas, RestriccionesColumnas, Casillas) :- 
    matriz_aleatoria(N, M, Casillas), % 1. Genera una matriz aleatoria de NxM
    restricciones_matriz(Casillas, RestriccionesFilas), % 2. Calcula las restricciones de las filas de la matriz generada
    transponer(Casillas, Columnas), % 3. Transpone la matriz para obtener las columnas
    restricciones_matriz(Columnas, RestriccionesColumnas). % 4. Calcula las restricciones de las columnas de la matriz transpuesta

% Genera una matriz aleatoria de NxM usando fila_aleatoria
matriz_aleatoria(0, _, []). % Caso base: si N es 0, la matriz está vacía
matriz_aleatoria(N, M, [Fila|Resto]) :- % Caso recursivo: generar una fila aleatoria y continuar con el resto de la matriz
    N > 0,
    fila_aleatoria(M, Fila),
    N1 is N - 1,
    matriz_aleatoria(N1, M, Resto).

% Genera una fila aleatoria de longitud M, obviamente de 0s y 1s
fila_aleatoria(0, []). % Caso base: si M es 0, la fila está vacía
fila_aleatoria(M, [X|Resto]) :- % Caso recursivo: generar un elemento aleatorio y continuar con el resto de la fila
    M > 0,
    random(0, 2, X), % genera X=0 o X=1 aleatoriamente
    M1 is M - 1,
    fila_aleatoria(M1, Resto).

% Calcula las restricciones de una matriz
restricciones_matriz([], []). % Caso base: Si la matriz está vacía, la lista de restricciones también.
restricciones_matriz([Fila|Resto], [Restriccion|RestoRestricciones]) :- % Caso recursivo: calcular las restricciones de la primera fila y continuar con el resto
    restricciones_fila(Fila, Restriccion),
    restricciones_matriz(Resto, RestoRestricciones).

% Calcula las restricciones de una fila
restricciones_fila([], []). % Caso base: Si la fila está vacía, la lista de restricciones también.
restricciones_fila([0|Resto], Restriccion) :- % Caso recursivo 1: si el primer elemento es 0, lo saltamos y continuamos con el resto de la fila
    restricciones_fila(Resto, Restriccion).
restricciones_fila([1|Resto], [Cuenta|RestoRestriccion]) :- % Caso recursivo 2: si el primer elemento es 1, contamos los unos consecutivos al principio de la fila
    contar_unos([1|Resto], Cuenta, RestoDespues),
    restricciones_fila(RestoDespues, RestoRestriccion).

% Cuenta el número de unos consecutivos al principio de la lista
contar_unos([], 0, []). % Caso base: si la lista está vacía, no hay unos que contar, devolvemos 0 y una lista vacía
contar_unos([0|Resto], 0, [0|Resto]). % Caso base: si el primer elemento es 0, no hay unos que contar, devolvemos 0 y el resto de la lista
contar_unos([1|Resto], N, RestoDespues) :- % Caso recursivo: si el primer elemento es 1, contamos los unos
    contar_unos(Resto, N1, RestoDespues),
    N is N1 + 1.