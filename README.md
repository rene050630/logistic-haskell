# Sistema Experto de Logística e Inventario

Sistema experto funcional para la evaluación de pedidos, optimización de contenedores y control de inventario. El núcleo de decisión está escrito en **Haskell**, con un modo interactivo por consola (CLI) y un **servidor HTTP REST** (`Scotty` + `Aeson` + `STM` + `WAI-CORS`) conectado a una interfaz web en HTML y JavaScript.

---

## Estructura del repositorio

```text
logistic-haskell/
├── app/
│   └── Main.hs              # Punto de entrada: consola interactiva (CLI) o servidor web (--web)
├── src/
│   ├── Tipos.hs             # Tipos algebraicos (ADT), clase Medible e instancias JSON
│   ├── Reglas.hs            # Validaciones del pedido, catálogo, flota y descuento de stock
│   ├── Optimizador.hs       # Cálculo de peso/volumen, recargo por distancia, cotización y trazas
│   └── Pruebas.hs           # Casos de prueba y verificación de reglas
└── web/
    ├── index.html           # Interfaz visual de inventario, armado de pedidos y trazas
    └── app.js               # Lógica de interfaz y consumo de la API HTTP con fetch
```

### Diseño funcional
* **Separación de capas:** `Tipos.hs`, `Reglas.hs` y `Optimizador.hs` concentran la lógica de dominio y cálculo sin efectos secundarios; `Main.hs` gestiona la entrada/salida por consola o las rutas HTTP y el estado mutable seguro en `TVar [Producto]` (`STM`).
* **Modelado explícito de resultados:** las decisiones logísticas y errores de validación se representan con tipos algebraicos (`DecisionLogistica`, `MotivoRechazo`), evitando fallos silenciosos.

---

## Requisitos y dependencias

* **GHC** (`ghc-9.10.3`) y **Cabal**.
* Navegador web moderno para abrir `web/index.html`.
* Dependencias en `logistica-haskell.cabal`:
  * `base`
  * `aeson`
  * `http-types`
  * `scotty`
  * `stm`
  * `text`
  * `wai-cors`

---

## Ejecución del proyecto

### 1. Modo consola (CLI)

```powershell
cabal run logistica-haskell
```

Permite revisar el catálogo y la flota, cotizar pedidos viendo la traza explicativa y confirmar despachos descontando stock en memoria.

### 2. Modo servidor web (`--web`)

```powershell
cabal run logistica-haskell -- --web
```

El separador `--` indica a Cabal que pase `--web` al ejecutable. El servidor inicia en **`http://localhost:3000`**.

### 3. Interfaz web

Abre `web/index.html` en tu navegador mientras el servidor Haskell está activo en `http://localhost:3000`. Desde ahí puedes:
1. Consultar el catálogo y el stock en tiempo real.
2. Armar un pedido con cantidades y distancia en kilómetros.
3. Cotizar el pedido para ver las opciones de contenedor ordenadas por costo total y la traza de auditoría.
4. Confirmar el despacho para descontar el stock de forma atómica en el servidor.

---

## Endpoints de la API (`--web`)

| Método | Ruta | Función |
| :--- | :--- | :--- |
| `GET` | `/api/catalogo` | Retorna el catálogo actual y el stock disponible en JSON. |
| `POST` | `/api/cotizar` | Recibe `{ "items": [...], "distanciaKm": number }` y devuelve viabilidad, cotizaciones y trazas. |
| `POST` | `/api/despachar` | Recibe `{ "items": [...], "distanciaKm": 0 }`, aplica `descontarStock` en `STM` y retorna el catálogo actualizado. |

---

## Reglas y criterios evaluados

1. **Validación previa (`Reglas.hs`):**
   * Rechaza pedidos vacíos (`PedidoVacio`).
   * Verifica que el producto exista (`ProductoInexistente`), no esté marcado como restringido (`ProductoRestringido`) y tenga stock suficiente (`StockInsuficiente`).
   * Comprueba compatibilidad entre las categorías de los productos solicitados (`IncompatibilidadCategorias`).
2. **Evaluación de flota y costos (`Optimizador.hs`):**
   * Calcula peso total (`kg`), volumen total ($\text{m}^3$) y costo de mercancía.
   * Evalúa los contenedores (`Pequeño`, `Mediano`, `Grande`), descartando los que superen su límite de peso o volumen y registrando cada paso en la traza.
   * Suma el costo base del contenedor más el recargo por tramos de distancia (`50 km`) y ordena las opciones viables de menor a mayor costo total.

---

## Casos de prueba principales

* **Pedido viable estándar:** productos disponibles y compatibles (por ejemplo, `p1` × `10` y `p2` × `5` a `85 km`), verificando cálculo de peso/volumen, recargo por distancia y ordenamiento de contenedores por costo total.
* **Producto restringido:** incluir `p3` (marcado como restringido) para comprobar el rechazo inmediato y la desactivación del botón de despacho.
* **Stock insuficiente o cero:** solicitar `p4` (sin stock) o una cantidad mayor a la disponible para verificar `StockInsuficiente`.
* **Categorías incompatibles:** combinar productos de categorías incompatibles en un mismo pedido (por ejemplo, `p1` y `p5`) para verificar `IncompatibilidadCategorias`.
* **Despacho y actualización de stock:** cotizar un pedido válido, confirmar el despacho y comprobar que el stock disminuye en la tabla y se conserva en el `TVar` del servidor al recargar la página.
