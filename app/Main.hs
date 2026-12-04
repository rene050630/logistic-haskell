{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Concurrent.STM (TVar, atomically, newTVarIO, readTVar, readTVarIO, writeTVar)
import Data.Aeson (FromJSON, ToJSON)
import GHC.Generics (Generic)
import Network.Wai.Middleware.Cors (cors, corsRequestHeaders, simpleCorsResourcePolicy)
import System.Environment (getArgs)
import System.IO (hFlush, stdout)
import Text.Printf (printf)
import Web.Scotty

import Optimizador
import Reglas
import Tipos

-- ==============================================================================
-- TIPOS DE INTERCAMBIO JSON PARA LA API WEB
-- ==============================================================================

data SolicitudCotizacion = SolicitudCotizacion
    { items       :: [ItemPedido]
    , distanciaKm :: Double
    } deriving (Show, Generic)

instance FromJSON SolicitudCotizacion

data RespuestaCotizacion = RespuestaCotizacion
    { viable       :: Bool
    , cotizaciones :: [CotizacionEnvio]
    , motivos      :: [MotivoRechazo]
    , trazas       :: [String]
    } deriving (Show, Generic)

instance ToJSON RespuestaCotizacion

-- ==============================================================================
-- PUNTO DE ENTRADA: CLI POR DEFECTO O SERVIDOR WEB CON `--web`
-- ==============================================================================

main :: IO ()
main = do
    args <- getArgs
    if "--web" `elem` args
        then iniciarServidorWeb
        else iniciarCli

iniciarCli :: IO ()
iniciarCli = do
    putStrLn "============================================================"
    putStrLn "  SISTEMA EXPERTO DE LOGISTICA E INVENTARIO (MIPYME)"
    putStrLn "  (Tip: use 'cabal run logistica-haskell -- --web' para modo servidor HTTP)"
    putStrLn "============================================================"
    buclePrincipal catalogoProductos

iniciarServidorWeb :: IO ()
iniciarServidorWeb = do
    estadoCatalogo <- newTVarIO catalogoProductos
    putStrLn "Servidor Haskell escuchando en http://localhost:3000"
    putStrLn "Rutas disponibles: GET /api/catalogo, POST /api/cotizar, POST /api/despachar"
    hFlush stdout
    scotty 3000 $ do
        middleware $ cors (const $ Just simpleCorsResourcePolicy
            { corsRequestHeaders = ["Content-Type"]
            })

        get "/api/catalogo" $ do
            cats <- liftIO (readTVarIO estadoCatalogo)
            json cats

        post "/api/cotizar" $ do
            req <- jsonData
            cats <- liftIO (readTVarIO estadoCatalogo)
            let decision = procesarPedido cats flotaContenedores (distanciaKm req) (items req)
            case decision of
                EnviosViables cots trzs ->
                    json RespuestaCotizacion
                        { viable       = True
                        , cotizaciones = cots
                        , motivos      = []
                        , trazas       = trzs
                        }
                EnvioRechazado mots trzs ->
                    json RespuestaCotizacion
                        { viable       = False
                        , cotizaciones = []
                        , motivos      = mots
                        , trazas       = trzs
                        }

        post "/api/despachar" $ do
            req <- jsonData
            nuevoCat <- liftIO $ atomically $ do
                actual <- readTVar estadoCatalogo
                let actualizado = descontarStock actual (items req)
                writeTVar estadoCatalogo actualizado
                return actualizado
            json nuevoCat

-- ==============================================================================
-- BUCLE INTERACTIVO DE CONSOLA (HITO 3)
-- ==============================================================================

buclePrincipal :: [Producto] -> IO ()
buclePrincipal catalogoActual = do
    putStrLn "\nSeleccione una opcion:"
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

esperarEnter :: IO ()
esperarEnter = do
    putStr "\nPresione Enter para volver al menu principal..."
    hFlush stdout
    _ <- getLine
    return ()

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