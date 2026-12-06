# Damas Españolas en Haskell

Implementación del juego de **Damas Españolas** en Haskell siguiendo un enfoque de programación declarativa y pura, con separación estricta entre la lógica del dominio (`Board`, `Rules`, `AI`) y las capas de entrada/salida (`UI`, consola y servidor web).

El proyecto soporta partidas de **2 jugadores** y **Jugador vs. IA** (con estrategias `Random`, `Greedy` y `Minimax` con poda alfa-beta), tanto desde **terminal** como mediante una **interfaz web interactiva**, además de incluir una suite de pruebas automatizadas y un ejecutable de **torneo IA vs. IA**.

---

## Reglas Implementadas

- **Tablero:** cuadrícula de $8 \times 8$ casillas en la que se juega sobre las casillas oscuras (`(fila + columna) mod 2 == 1`). Cada bando comienza con 12 fichas normales (`White` en filas 5–7 y `Black` en filas 0–2). Inicia la partida `White`.
- **Movimiento de fichas normales (`Normal`):** avanzan una casilla en diagonal hacia adelante (`White` hacia la fila `0`, `Black` hacia la fila `7`).
- **Dama de largo alcance (`King`):** al alcanzar la última fila del rival, una ficha corona a `King`. Las damas se desplazan y capturan a distancia en cualquiera de las 4 direcciones diagonales sobre casillas libres.
- **Captura obligatoria:** si el jugador en turno dispone de al menos una captura legal, se descartan automáticamente todos los movimientos simples (`legalMoves`).
- **Capturas múltiples en cadena:** tras efectuar una captura, si la misma ficha puede seguir capturando desde la casilla de aterrizaje, encadena los saltos dentro del mismo turno (`extendCapture`). Si una ficha `Normal` alcanza la fila de coronación durante una captura, corona y finaliza su turno.
- **Condición de victoria:** gana el jugador que deje al oponente sin fichas o sin movimientos legales disponibles (`gameStatus`).

---

## Arquitectura del Proyecto

```text
Proyecto-Declarativa/
├── app/
│   ├── Main.hs               # Ejecutable de consola (menú de modo, bando, estrategia y bucle de juego)
│   ├── WebMain.hs            # Servidor HTTP (Scotty + Warp) con API JSON y archivos estáticos
│   └── Tournament.hs         # Ejecutable de benchmark y torneo automatizado IA vs. IA
├── src/
│   ├── Board.hs              # Tipos algebraicos (Player, Rank, Piece, Square, Board) y operaciones puras
│   ├── Rules.hs              # Generación de movimientos, captura obligatoria, cadenas, coronación y fin de juego
│   ├── AI.hs                 # Evaluación heurística y estrategias (Random, Greedy, Minimax con poda alfa-beta)
│   ├── UI.hs                 # Renderizado del tablero en terminal y selección segura de jugadas
│   └── WebTypes.hs           # DTOs y serialización JSON (ToJSON / FromJSON con Aeson)
├── web/
│   ├── index.html            # Estructura de la interfaz web y controles de partida
│   ├── styles.css            # Estilos del tablero 8x8, piezas, selección y resaltado de capturas
│   └── app.js                # Lógica cliente: selección de piezas, resaltado legal y peticiones fetch()
├── test/
│   └── Spec.hs               # Pruebas unitarias (HUnit) y basadas en propiedades (QuickCheck)
├── Proyecto-Declarativa.cabal# Definición de librería, ejecutables y suite de pruebas
└── README.md
```

---

## Requisitos y Compilación

- **GHC** (`9.10.x` o compatible) y **Cabal** (`>= 3.0`).
- Dependencias principales gestionadas por Cabal: `base`, `random`, `aeson`, `scotty`, `warp`, `text`, `http-types`, `HUnit` y `QuickCheck`.

Para compilar todos los objetivos del proyecto:

```bash
cabal update
cabal build all
```

---

## Ejecución

### 1. Modo Consola (Terminal)
Inicia el menú interactivo en terminal para elegir entre **2 Jugadores** o **Jugador vs. IA**, bando (`White` / `Black`), estrategia de IA y profundidad de búsqueda:

```bash
cabal run Proyecto-Declarativa
```

### 2. Interfaz Web
Arranca el servidor web local en el puerto `3000`:

```bash
cabal run damas-web
```

Luego abre `http://localhost:3000` en el navegador. La interfaz permite configurar modo, bando, estrategia (`Random`, `Greedy`, `Minimax`) y profundidad, seleccionar piezas con clic y visualizar movimientos legales y capturas obligatorias resaltadas.

**Endpoints JSON disponibles:**
- `GET /api/state` — Devuelve el tablero actual, jugador en turno, estado de la partida (`InProgress` / `Won`), movimientos legales y última jugada.
- `POST /api/new-game` — Reinicia la partida con `{ "mode", "humanSide", "strategy", "depth" }`.
- `POST /api/move` — Valida y aplica un movimiento `{ "from": [r1, c1], "to": [r2, c2] }` y ejecuta la respuesta de la IA si corresponde.

### 3. Pruebas Unitarias y de Propiedades
Ejecuta la suite de pruebas con `HUnit` y `QuickCheck`:

```bash
cabal test
```

### 4. Torneo IA vs. IA
Ejecuta las series automatizadas de enfrentamientos entre estrategias de IA:

```bash
cabal run damas-tournament
```

---

## Estrategias de Inteligencia Artificial (`src/AI.hs`)

1. **`Random` (`randomMove`):** selecciona uniformemente al azar entre los movimientos legales disponibles. Sirve como línea base.
2. **`Greedy` (`greedyMove`):** evalúa cada movimiento legal a profundidad 1 (`evaluate`) según la diferencia de material (`Normal = 100`, `King = 180`) y estados terminales (`±100000`), eligiendo la mejora inmediata.
3. **`Minimax` con Poda Alfa-Beta (`minimaxMove`):** explora el árbol de juego a profundidad configurable alternando niveles de maximización y minimización. Incorpora **ordenación de jugadas** (`orderMoves`, priorizando capturas) para maximizar los cortes alfa-beta y **evaluación estricta** (`seq`, `foldl'`) para reducir el consumo de memoria y tiempo de respuesta.

---

## Resultados del Torneo IA vs. IA

Series de **10 partidas** por enfrentamiento (límite de 200 turnos por partida):

| Enfrentamiento (`White` vs. `Black`) | Partidas | Victorias `White` | Victorias `Black` | Empates / Límite | Turnos medios | Tiempo medio / partida | Tiempo máx. / partida |
| :--- | :---: | :---: | :---: | :---: | :---: | :---: | :---: |
| `Greedy` vs. `Random` | 10 | 3 | 7 | 0 | 52.1 | 1.6 ms | 15.6 ms |
| `Minimax(2)` vs. `Greedy` | 10 | 10 | 0 | 0 | 39.0 | 6.2 ms | 15.6 ms |
| `Minimax(3)` vs. `Greedy` | 10 | 10 | 0 | 0 | 49.0 | 18.8 ms | 31.2 ms |
| `Greedy` vs. `Minimax(3)` | 10 | 0 | 10 | 0 | 42.0 | 14.1 ms | 15.6 ms |
| `Minimax(4)` vs. `Minimax(2)` | 10 | 10 | 0 | 0 | 67.0 | 118.8 ms | 140.6 ms |

### Conclusiones de la Comparativa
- **`Minimax` domina frente a `Greedy`:** tanto a profundidad 2 como a profundidad 3, `Minimax` gana el **100 %** de las partidas jugando con `White` y también el **100 %** jugando con `Black` (`Greedy` vs. `Minimax(3)`), ya que anticipa secuencias de captura que la búsqueda voraz de un solo paso no detecta.
- **Compromiso profundidad vs. coste computacional:** `Minimax(4)` vence en todas las partidas a `Minimax(2)` (10–0), incrementando el tiempo medio por partida de `6.2 ms` a `118.8 ms`, manteniéndose en tiempos interactivos gracias a la poda alfa-beta y la ordenación de jugadas.
- **Comportamiento de `Greedy` frente a `Random`:** en una muestra de 10 partidas sin horizonte táctico más allá de 1 jugada, la ventaja del segundo turno (`Black`) y la aleatoriedad en intercambios tempranos permitieron a `Random` imponerse en 7 ocasiones.