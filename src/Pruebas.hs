module Pruebas where

import Data.List (sort)
import Tipos
import Reglas
import Optimizador

afirmar :: String -> Bool -> IO Bool
afirmar nombreCondicion True = do
    putStrLn $ "  [PASS] " ++ nombreCondicion
    return True
afirmar nombreCondicion False = do
    putStrLn $ "  [FAIL] " ++ nombreCondicion
    return False

casoPedidoValidoOrdenado :: IO Bool
casoPedidoValidoOrdenado = do
    putStrLn "\nCaso 1: Pedido valido con multiples contenedores viables y ordenados"
    let items = [ItemPedido "p1" 20, ItemPedido "p2" 10]
        res   = procesarPedido catalogoProductos flotaContenedores 85.0 items
    case res of
        EnviosViables cots trazas -> do
            ok1 <- afirmar "Devuelve EnviosViables" True
            ok2 <- afirmar "Hay 3 cotizaciones viables" (length cots == 3)
            ok3 <- afirmar "Estan ordenadas de menor a mayor costo total" (cots == sort cots)
            ok4 <- afirmar "La mas barata es Pequeño ($83.0)"
                (not (null cots) && cotContenedor (head cots) == Pequeño && abs (cotCostoTotal (head cots) - 83.0) < 1e-6)
            ok5 <- afirmar "Incluye traza explicativa no vacia" (not (null trazas))
            return (and [ok1, ok2, ok3, ok4, ok5])
        EnvioRechazado _ _ ->
            afirmar "Se esperaba EnviosViables pero fue rechazado" False

casoIncompatibilidadCategorias :: IO Bool
casoIncompatibilidadCategorias = do
    putStrLn "\nCaso 2: Rechazo por incompatibilidad de categorias (Granos vs Limpieza)"
    let items = [ItemPedido "p1" 10, ItemPedido "p5" 5]
        res   = procesarPedido catalogoProductos flotaContenedores 50.0 items
    case res of
        EnvioRechazado motivos _ -> do
            let esperado = IncompatibilidadCategorias Granos Limpieza
            afirmar "Detecta IncompatibilidadCategorias Granos Limpieza" (esperado `elem` motivos)
        EnviosViables _ _ ->
            afirmar "Se esperaba rechazo por incompatibilidad" False

casoRestringidoYSinStock :: IO Bool
casoRestringidoYSinStock = do
    putStrLn "\nCaso 3: Multiples errores simultaneos (producto restringido y sin stock)"
    let items = [ItemPedido "p3" 2, ItemPedido "p4" 5]
        res   = procesarPedido catalogoProductos flotaContenedores 30.0 items
    case res of
        EnvioRechazado motivos _ -> do
            ok1 <- afirmar "Detecta ProductoRestringido \"p3\"" (ProductoRestringido "p3" `elem` motivos)
            ok2 <- afirmar "Detecta StockInsuficiente \"p4\" 5 0" (StockInsuficiente "p4" 5 0 `elem` motivos)
            return (ok1 && ok2)
        EnviosViables _ _ ->
            afirmar "Se esperaba rechazo por restriccion y stock" False

casoExcedeTodosLosContenedores :: IO Bool
casoExcedeTodosLosContenedores = do
    putStrLn "\nCaso 4: Carga valida en stock pero superior a todos los contenedores"
    let items = [ItemPedido "p1" 500, ItemPedido "p2" 200] -- 684 kg, excede Pequeño (100) y Mediano (500), revisemos volumen o peso
        -- Para superar Grande (1500 kg / 8.0 m3), usamos un catalogo temporal con un producto de 2000 kg
        prodPesado = Producto "px" "Bloque Acero" Granos 2000.0 0.5 10.0 10 False
        res        = procesarPedido [prodPesado] flotaContenedores 20.0 [ItemPedido "px" 1]
    case res of
        EnvioRechazado motivos _ ->
            afirmar "Rechaza por ExcedeCapacidadContenedor en todos los contenedores"
                (length motivos == length flotaContenedores && all esExceso motivos)
        EnviosViables _ _ ->
            afirmar "Se esperaba rechazo por exceso de capacidad" False
  where
    esExceso (ExcedeCapacidadContenedor _) = True
    esExceso _                             = False

casoEvaluacionPerezosaDistancia :: IO Bool
casoEvaluacionPerezosaDistancia = do
    putStrLn "\nCaso 5: Escala infinita de recargo por distancia (evaluacion perezosa)"
    ok1 <- afirmar "0 km tiene recargo $0.0"   (abs (calcularRecargoPorKm 0.0 - 0.0) < 1e-6)
    ok2 <- afirmar "50 km tiene recargo $5.0"  (abs (calcularRecargoPorKm 50.0 - 5.0) < 1e-6)
    ok3 <- afirmar "85 km tiene recargo $10.0" (abs (calcularRecargoPorKm 85.0 - 10.0) < 1e-6)
    ok4 <- afirmar "120 km tiene recargo $15.0" (abs (calcularRecargoPorKm 120.0 - 15.0) < 1e-6)
    return (and [ok1, ok2, ok3, ok4])

casoDescuentoStockInmutable :: IO Bool
casoDescuentoStockInmutable = do
    putStrLn "\nCaso 6: Descuento de stock sin mutar el catalogo original"
    let items       = [ItemPedido "p1" 120]
        actualizado = descontarStock catalogoProductos items
        origP1      = buscarProducto "p1" catalogoProductos
        actP1       = buscarProducto "p1" actualizado
    ok1 <- afirmar "Catalogo original conserva stock 500"
        (maybe False (\p -> stockDisponible p == 500) origP1)
    ok2 <- afirmar "Nuevo catalogo refleja stock 380"
        (maybe False (\p -> stockDisponible p == 380) actP1)
    return (ok1 && ok2)
correrTodasLasPruebas :: IO ()
correrTodasLasPruebas = do
    putStrLn "=== EJECUTANDO BATERIA DE CASOS DE PRUEBA ==="
    resultados <- sequence
        [ casoPedidoValidoOrdenado
        , casoIncompatibilidadCategorias
        , casoRestringidoYSinStock
        , casoExcedeTodosLosContenedores
        , casoEvaluacionPerezosaDistancia
        , casoDescuentoStockInmutable
        ]
    let total   = length resultados
        pasaron = length (filter id resultados)
    putStrLn $ "\nResultado: " ++ show pasaron ++ "/" ++ show total ++ " pruebas superadas."