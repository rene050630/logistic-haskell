{-# LANGUAGE DeriveGeneric #-}

module Tipos where

import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)

-- Derivamos Eq y Ord para comparar categorías y ordenar resultados
data Categoria
    = Granos
    | Líquidos
    | Limpieza
    | Lácteos
    | Químicos
    deriving (Show, Eq, Ord, Generic)

instance ToJSON Categoria
instance FromJSON Categoria

data TipoContenedor
    = Pequeño
    | Mediano
    | Grande
    deriving (Show, Eq, Ord, Generic)

instance ToJSON TipoContenedor
instance FromJSON TipoContenedor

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
    } deriving (Show, Eq, Generic)

instance ToJSON Producto
instance FromJSON Producto

data Contenedor = Contenedor
    { contTipo        :: TipoContenedor
    , capacidadPesoKg :: Double
    , capacidadVolM3  :: Double
    , costoBaseEnvio  :: Double
    } deriving (Show, Eq, Generic)

instance ToJSON Contenedor
instance FromJSON Contenedor

data ItemPedido = ItemPedido
    { itemProdId   :: String
    , itemCantidad :: Int
    } deriving (Show, Eq, Generic)

instance FromJSON ItemPedido
instance ToJSON ItemPedido

-- Evita excepciones en tiempo de ejecución modelando el éxito o fallo en el tipo
data MotivoRechazo
    = ProductoInexistente String
    | StockInsuficiente String Int Int       -- ID, Solicitado, Disponible
    | ProductoRestringido String             -- ID
    | IncompatibilidadCategorias Categoria Categoria
    | ExcedeCapacidadContenedor TipoContenedor
    | PedidoVacio
    deriving (Show, Eq, Generic)

instance ToJSON MotivoRechazo

data CotizacionEnvio = CotizacionEnvio
    { cotContenedor     :: TipoContenedor
    , cotPesoTotal      :: Double
    , cotVolumenTotal   :: Double
    , cotCostoProductos :: Double
    , cotCostoEnvio     :: Double
    , cotCostoTotal     :: Double
    } deriving (Show, Eq, Generic)

instance ToJSON CotizacionEnvio

-- Ordenamos cotizaciones automáticamente por costo total
instance Ord CotizacionEnvio where
    compare c1 c2 = compare (cotCostoTotal c1) (cotCostoTotal c2)

-- Resultado final del motor deductivo con traza de auditoría
data DecisionLogistica
    = EnviosViables [CotizacionEnvio] [String]   -- Lista ordenada de opciones + Trazas
    | EnvioRechazado [MotivoRechazo] [String]    -- Lista de errores detectados + Trazas
    deriving (Show, Eq, Generic)

instance ToJSON DecisionLogistica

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