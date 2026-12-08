# Lenguajes de Programación

Repositorio con las prácticas de la asignatura **Lenguajes de Programación**.

En este repositorio se incluyen dos prácticas: una en **Prolog** y otra en **Lisp**.

## Contenido

| Archivo | Lenguaje | Descripción |
|---|---|---|
| `nonograma.pl` | Prolog | Resolución de nonogramas mediante backtracking y verificación de restricciones |
| `practica.lsp` | Lisp | Generación aleatoria de laberintos y juego de exploración por consola/ventana gráfica |

## Estructura del repositorio

```text
.
├── nonograma.pl
├── practica.lsp
└── README.md
```

## Práctica 1: Nonogramas en Prolog

Implementación de un solucionador de nonogramas en Prolog.

El predicado principal es:

```prolog
nonograma(RestriccionesFilas, RestriccionesColumnas, Casillas).
```

- `RestriccionesFilas`: lista de listas con las restricciones de cada fila.
- `RestriccionesColumnas`: lista de listas con las restricciones de cada columna.
- `Casillas`: matriz solución de `0`s (huecos vacíos) y `1`s (huecos rellenos).

Ejemplo de consulta:

```prolog
?- nonograma([[5], [], [2, 1], [1], [1, 2]],
             [[1, 1], [1, 1], [1, 1, 1], [1, 2], [1, 1]],
             Casillas).
```

La implementación incluye:

- creación de la matriz inicial,
- generación de filas válidas mediante backtracking,
- verificación de restricciones por filas y por columnas,
- transposición de matrices para validar columnas.

Funcionalidades opcionales incluidas:

- nonogramas rectangulares `N x M`,
- generación aleatoria de nonogramas mediante `genera_nonograma/5`.

## Práctica 2: Laberintos en Lisp

Implementación en Lisp de un generador de laberintos y de un pequeño juego de exploración.

El archivo incluye dos partes:

1. **Generación de laberintos** mediante DFS (búsqueda en profundidad) con selección aleatoria de vecinos.
2. **Juego de exploración**, donde el jugador parte de la entrada y debe alcanzar la salida con el mínimo número de pasos posible.

Funciones principales:

```lisp
(genera "laberint.txt")
(genera-param "laberint.txt" filas columnas)
(explora "laberint.txt")
```

- `genera`: crea un laberinto aleatorio de `25 x 25` y lo guarda en el archivo indicado.
- `genera-param`: permite indicar filas y columnas (tamaño mínimo `25 x 25`).
- `explora`: carga un laberinto y permite jugar moviéndose con las teclas de dirección o `WASD`.

Funcionalidades opcionales incluidas:

- laberintos rectangulares (no necesariamente cuadrados),
- tamaño de celda adaptativo según las dimensiones del laberinto,
- tamaños superiores a `25 x 25` (hasta aproximadamente `45 x 45` por limitaciones de pila),
- clasificación de mejores tiempos en un archivo de texto.

## Entornos y tecnologías

- **Prolog**: intérprete de Prolog (por ejemplo, SWI-Prolog).
- **Lisp**: entorno XLISP-PLUS, necesario para las funciones gráficas (`cls`, `color`, `move`, `draw`, `get-key`, etc.).

## Ejecución

### Prolog

```bash
swipl nonograma.pl
```

Y, en la consola de Prolog, lanzar la consulta `nonograma/3` con las restricciones deseadas.

### Lisp

Cargar el archivo `practica.lsp` en XLISP-PLUS y ejecutar, por ejemplo:

```lisp
(genera "laberint.txt")
(explora "laberint.txt")
```