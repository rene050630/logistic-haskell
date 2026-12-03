module Reglas where

import Data.List (nub)
import Tipos

-- ==============================================================================
-- CATÁLOGO DE DATOS PUROS (Inmutables)
-- ==============================================================================

catalogoProductos :: [Producto]
catalogoProductos =
    [ Producto "p1" "Arroz 1kg"          Granos   1.00 0.0012 1.50 500 False
    , Producto "p2" "Aceite Vegetal 1L"  Líquidos 0.92 0.0011 2.80 200 False
    , Producto "p3" "Detergente 5kg"     Limpieza 5.00 0.0060 8.50  50 True   -- Restringido
    , Producto "p4" "Leche en Polvo 1kg" Lácteos  1.00 0.0015 4.20   0 False  -- Sin stock
    , Producto "p5" "Jabon de Bano"      Limpieza 0.20 0.0003 0.80 150 False
    , Producto "p6" "Solvente Industrial" Químicos 4.50 0.0050 12.0  30 False
    ]

flotaContenedores :: [Contenedor]
flotaContenedores =
    [ Contenedor Pequeño 100.0 0.5  15.0
    , Contenedor Mediano  500.0 2.5  40.0
    , Contenedor Grande  1500.0 8.0 100.0
    ]

-- ==============================================================================
-- BÚSQUEDA Y REGLAS DE INCOMPATIBILIDAD
-- ==============================================================================

buscarProducto :: String -> [Producto] -> Maybe Producto
buscarProducto pid catalogo =
    case filter (\p -> prodId p == pid) catalogo of
        (p:_) -> Just p
        []    -> Nothing

-- Matriz declarativa de incompatibilidades sanitarias/químicas
sonCategoriasIncompatibles :: Categoria -> Categoria -> Bool
sonCategoriasIncompatibles c1 c2
    | c1 == c2  = False
    | otherwise = (c1, c2) `elem` paresProhibidos || (c2, c1) `elem` paresProhibidos
  where
    paresProhibidos =
        [ (Granos, Limpieza), (Granos, Químicos)
        , (Lácteos, Limpieza), (Lácteos, Químicos)
        , (Líquidos, Químicos), (Limpieza, Químicos)
        ]

-- Detecta conflictos cruzados usando Comprensión de Listas
detectarIncompatibilidades :: [Producto] -> [MotivoRechazo]
detectarIncompatibilidades prods =
    nub [ IncompatibilidadCategorias (prodCategoria p1) (prodCategoria p2)
        | p1 <- prods
        , p2 <- prods
        , prodId p1 < prodId p2 -- Evita duplicados simétricos
        , sonCategoriasIncompatibles (prodCategoria p1) (prodCategoria p2)
        ]

-- ==============================================================================
-- VALIDACIÓN DE LÍNEAS DEL PEDIDO
-- ==============================================================================

-- Valida un ítem individual y devuelve Either (Error o el Producto resuelto)
validarItem :: [Producto] -> ItemPedido -> Either MotivoRechazo (Producto, Int)
validarItem catalogo (ItemPedido pid cant) =
    case buscarProducto pid catalogo of
        Nothing -> Left (ProductoInexistente pid)
        Just prod
            | esRestringido prod          -> Left (ProductoRestringido pid)
            | cant <= 0                   -> Left (StockInsuficiente pid cant (stockDisponible prod))
            | cant > stockDisponible prod -> Left (StockInsuficiente pid cant (stockDisponible prod))
            | otherwise                   -> Right (prod, cant)

-- Valida todo el carrito recolectando todos los errores o devolviendo los pares válidos
validarPedidoCompleto :: [Producto] -> [ItemPedido] -> Either [MotivoRechazo] [(Producto, Int)]
validarPedidoCompleto _ [] = Left [PedidoVacio]
validarPedidoCompleto catalogo items
    | not (null errores)        = Left errores
    | not (null conflictosCat)  = Left conflictosCat
    | otherwise                 = Right validos
  where
    resultados    = map (validarItem catalogo) items
    errores       = [ err | Left err <- resultados ]
    validos       = [ ok  | Right ok <- resultados ]
    productosOk   = map fst validos
    conflictosCat = detectarIncompatibilidades productosOk
    -- ==============================================================================
--ACTUALIZACIÓN DE INVENTARIO
-- ==============================================================================

-- Devuelve un nuevo catálogo descontando las cantidades confirmadas
descontarStock :: [Producto] -> [ItemPedido] -> [Producto]
descontarStock catalogo items = map actualizarProducto catalogo
  where
    cantidadesPorId :: [(String, Int)]
    cantidadesPorId = [ (itemProdId it, itemCantidad it) | it <- items ]

    cantidadDescontar :: String -> Int
    cantidadDescontar pid = sum [ cant | (idP, cant) <- cantidadesPorId, idP == pid ]

    actualizarProducto :: Producto -> Producto
    actualizarProducto prod =
        let desc       = cantidadDescontar (prodId prod)
            nuevoStock = max 0 (stockDisponible prod - desc)
        in prod { stockDisponible = nuevoStock }