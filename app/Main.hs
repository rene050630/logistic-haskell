module Main where

import System.IO (hFlush, stdout)
import Text.Printf (printf)
import Tipos
import Reglas
import Optimizador

main :: IO ()
main = do
    putStrLn "============================================================"
    putStrLn "  SISTEMA EXPERTO DE LOGISTICA E INVENTARIO"
    putStrLn "============================================================"
    buclePrincipal catalogoProductos
esperarEnter :: IO ()
esperarEnter = do
    putStr "\nPresione Enter para volver al menu principal..."
    hFlush stdout
    _ <- getLine
    return ()
buclePrincipal :: [Producto] -> IO ()
buclePrincipal catalogoActual = do
    putStrLn ""
    putStrLn "Seleccione una opcion:"
    putStrLn "  1. Ver catalogo de productos y stock actual"
    putStrLn "  2. Ver flota de contenedores"
    putStrLn "  3. Cotizar pedido y ver traza explicativa"
    putStrLn "  4. Confirmar despacho y descontar stock"
    putStrLn "  5. Salir"
    putStr "> "
    hFlush stdout
    opcion <- getLine
    case opcion of
        "1" -> do
            mostrarCatalogo catalogoActual
            buclePrincipal catalogoActual
        "2" -> do
            mostrarFlota flotaContenedores
            buclePrincipal catalogoActual
        "3" -> do
            flujoCotizacion catalogoActual False
            buclePrincipal catalogoActual
        "4" -> do
            nuevoCatalogo <- flujoCotizacion catalogoActual True
            buclePrincipal nuevoCatalogo
        "5" ->
            putStrLn "Saliendo del sistema. Hasta pronto."
        _ -> do
            putStrLn "Opcion no valida. Intente de nuevo."
            buclePrincipal catalogoActual

mostrarCatalogo :: [Producto] -> IO ()
mostrarCatalogo prods = do
    putStrLn "\n--- CATALOGO ACTUAL ---"
    mapM_ imprimirLinea prods
    esperarEnter
  where
    imprimirLinea p = do
        let estado =
                (if esRestringido p then " [RESTRINGIDO]" else "")
                ++ (if stockDisponible p <= 0 then " [SIN STOCK]" else "")
        putStrLn $ printf "  %s | %-20s | Cat: %-8s | Peso: %.2f kg | Vol: %.4f m3 | $%.2f | Stock: %d%s"
            (prodId p)
            (prodNombre p)
            (show (prodCategoria p))
            (pesoKg p)
            (volumenM3 p)
            (precioUnitario p)
            (stockDisponible p)
            estado
    
mostrarFlota :: [Contenedor] -> IO ()
mostrarFlota conts = do
    putStrLn "\n--- FLOTA DE CONTENEDORES ---"
    mapM_ imprimirCont conts
    esperarEnter
  where
    imprimirCont c =
        putStrLn $ printf "  %-8s | Max Peso: %6.1f kg | Max Vol: %4.2f m3 | Base: $%.2f"
            (show (contTipo c))
            (capacidadPesoKg c)
            (capacidadVolM3 c)
            (costoBaseEnvio c)

flujoCotizacion :: [Producto] -> Bool -> IO [Producto]
flujoCotizacion catalogoActual confirmarDespacho = do
    items <- leerItems []
    putStr "Distancia de envio en km: "
    hFlush stdout
    distStr <- getLine
    let distancia = case reads distStr :: [(Double, String)] of
            [(d, "")] | d >= 0 -> d
            _                  -> 0.0
    let decision = procesarPedido catalogoActual flotaContenedores distancia items
    case decision of
        EnvioRechazado motivos trazas -> do
            putStrLn "\n[PEDIDO RECHAZADO]"
            mapM_ putStrLn trazas
            putStrLn "Motivos estructurados:"
            mapM_ (\m -> putStrLn $ "  - " ++ show m) motivos
            return catalogoActual

        EnviosViables cotizaciones trazas -> do
            putStrLn "\n[TRAZA DE AUDITORIA / EXPLICABILIDAD]"
            mapM_ putStrLn trazas
            putStrLn "\n[OPCIONES VIABLES ORDENADAS POR COSTO TOTAL]"
            mapM_ imprimirCotizacion cotizaciones
            if confirmarDespacho
                then do
                    putStr "\nConfirmar despacho y descontar stock? (s/n): "
                    hFlush stdout
                    resp <- getLine
                    if resp == "s" || resp == "S"
                        then do
                            let actualizado = descontarStock catalogoActual items
                            putStrLn "Stock actualizado en memoria (nuevo estado inmutable generado)."
                            return actualizado
                        else do
                            putStrLn "Despacho cancelado. El inventario no se modifico."
                            return catalogoActual
                else return catalogoActual

leerItems :: [ItemPedido] -> IO [ItemPedido]
leerItems acum = do
    putStr "ID de producto (o Enter para finalizar): "
    hFlush stdout
    pid <- getLine
    if null pid
        then return (reverse acum)
        else do
            putStr "Cantidad: "
            hFlush stdout
            cantStr <- getLine
            case reads cantStr :: [(Int, String)] of
                [(cant, "")] -> leerItems (ItemPedido pid cant : acum)
                _ -> do
                    putStrLn "Cantidad invalida. Ingrese un numero entero."
                    leerItems acum

imprimirCotizacion :: CotizacionEnvio -> IO ()
imprimirCotizacion c =
    putStrLn $ printf "  Contenedor: %-8s | Peso: %.2f kg | Vol: %.4f m3 | Mercancia: $%.2f | Envio: $%.2f | TOTAL: $%.2f"
        (show (cotContenedor c))
        (cotPesoTotal c)
        (cotVolumenTotal c)
        (cotCostoProductos c)
        (cotCostoEnvio c)
        (cotCostoTotal c)