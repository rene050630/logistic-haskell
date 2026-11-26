module Tipos where

-- Derivamos Eq y Ord para comparar categorías y ordenar resultados
data Categoria
    = Granos
    | Líquidos
    | Limpieza
    | Lácteos
    | Químicos
    deriving (Show, Eq, Ord)

data TipoContenedor
    = Pequeño
    | Mediano
    | Grande
    deriving (Show, Eq, Ord)

-- Generan automáticamente las funciones extractoras
data Producto = Producto
    { prodId          :: String
    , prodNombre      :: String
    , prodCategoria   :: Categoria
    , pesoKg          :: Double
    , volumenM3       :: Double
    , precioUnitario  :: Double
    , stockDisponible :: Int
    , esRestringido   :: Bool
    } deriving (Show, Eq)

data Contenedor = Contenedor
    { contTipo        :: TipoContenedor
    , capacidadPesoKg :: Double
    , capacidadVolM3  :: Double
    , costoBaseEnvio  :: Double
    } deriving (Show, Eq)

data ItemPedido = ItemPedido
    { itemProdId   :: String
    , itemCantidad :: Int
    } deriving (Show, Eq)

-- Evita excepciones en tiempo de ejecución modelando el éxito o fallo en el tipo
data MotivoRechazo
    = ProductoInexistente String
    | StockInsuficiente String Int Int       -- ID, Solicitado, Disponible
    | ProductoRestringido String             -- ID
    | IncompatibilidadCategorias Categoria Categoria
    | ExcedeCapacidadContenedor TipoContenedor
    | PedidoVacio
    deriving (Show, Eq)

data CotizacionEnvio = CotizacionEnvio
    { cotContenedor     :: TipoContenedor
    , cotPesoTotal      :: Double
    , cotVolumenTotal   :: Double
    , cotCostoProductos :: Double
    , cotCostoEnvio     :: Double
    , cotCostoTotal     :: Double
    } deriving (Show, Eq)

-- Ordenamos cotizaciones automáticamente por costo total
instance Ord CotizacionEnvio where
    compare c1 c2 = compare (cotCostoTotal c1) (cotCostoTotal c2)

-- Resultado final del motor deductivo con traza de auditoría 
data DecisionLogistica
    = EnviosViables [CotizacionEnvio] [String]   -- Lista ordenada de opciones + Trazas
    | EnvioRechazado [MotivoRechazo] [String]    -- Lista de errores detectados + Trazas
    deriving (Show, Eq)

-- Define un comportamiento polimórfico para calcular magnitudes físicas
class Medible a where
    obtenerPeso    :: a -> Double
    obtenerVolumen :: a -> Double

instance Medible Producto where
    obtenerPeso    = pesoKg
    obtenerVolumen = volumenM3

instance Medible Contenedor where
    obtenerPeso    = capacidadPesoKg
    obtenerVolumen = capacidadVolM3