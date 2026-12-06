module Optimizador where

import Data.List (sort)
import Tipos
import Reglas
import Text.Printf (printf)

-- ==============================================================================
-- REDONDEO NUMÉRICO
-- ==============================================================================

redondearDecimales :: Int -> Double -> Double
redondearDecimales n x =
    let factor = 10 ^ n :: Double
    in fromIntegral (round (x * factor) :: Integer) / factor

-- ==============================================================================
-- EVALUACIÓN PEREZOSA
-- ==============================================================================

-- Lista infinita de tramos de distancia (km) y recargo por combustible
escalasRecargoDistancia :: [(Double, Double)]
escalasRecargoDistancia =
    [ (fromIntegral km, fromIntegral tramo * 5.0)
    | (tramo, km) <- zip ([0..] :: [Integer]) ([0, 50..] :: [Integer])
    ]

-- Obtiene el recargo consumiendo bajo demanda la lista infinita con dropWhile
calcularRecargoPorKm :: Double -> Double
calcularRecargoPorKm distanciaKm =
    case dropWhile (\(limiteKm, _) -> limiteKm < distanciaKm) escalasRecargoDistancia of
        (_, recargo) : _ -> recargo
        []               -> 0.0

-- ==============================================================================
-- CÁLCULOS AGREGADOS CON ORDEN SUPERIOR Y CLASES DE TIPOS
-- ==============================================================================

calcularTotalesFisicos :: Medible a => [(a, Int)] -> (Double, Double)
calcularTotalesFisicos = foldr acumular (0.0, 0.0)
  where
    acumular (item, cant) (accPeso, accVol) =
        let c = fromIntegral cant
        in (accPeso + obtenerPeso item * c, accVol + obtenerVolumen item * c)

calcularCostoMercancia :: [(Producto, Int)] -> Double
calcularCostoMercancia = foldr (\(p, cant) acc -> acc + precioUnitario p * fromIntegral cant) 0.0

-- ==============================================================================
-- EVALUACIÓN DE CONTENEDORES CON TRAZABILIDAD
-- ==============================================================================

-- Evalúa un contenedor específico y devuelve (Maybe Cotizacion, MensajeTraza)
evaluarContenedorConTraza :: Double -> Double -> Double -> Double -> Contenedor -> (Maybe CotizacionEnvio, String)
evaluarContenedorConTraza pesoTot volTot costoProd recargoKm cont
    | pesoTot > obtenerPeso cont =
        ( Nothing
        , "[DESCARTADO] Contenedor " ++ show (contTipo cont)
          ++ ": peso del pedido (" ++ show pesoTot ++ " kg) excede capacidad (" ++ show (obtenerPeso cont) ++ " kg)."
        )
    | volTot > obtenerVolumen cont =
        ( Nothing
        , "[DESCARTADO] Contenedor " ++ show (contTipo cont)
          ++ ": volumen (" ++ printf "%.4f" (redondearDecimales 4 volTot) ++ " m3) excede capacidad (" ++ printf "%.4f" (obtenerVolumen cont) ++ " m3)."
        )
    | otherwise =
        let envioTotal   = costoBaseEnvio cont + recargoKm
            totalFinal   = costoProd + envioTotal
            volRedondeado = redondearDecimales 4 volTot
            cotizacion   = CotizacionEnvio
                { cotContenedor     = contTipo cont
                , cotPesoTotal      = pesoTot
                , cotVolumenTotal   = volRedondeado
                , cotCostoProductos = costoProd
                , cotCostoEnvio     = envioTotal
                , cotCostoTotal     = totalFinal
                }
        in ( Just cotizacion
           , "[VIABLE] Contenedor " ++ show (contTipo cont)
             ++ ": cumple peso y volumen. Costo envio: $" ++ show envioTotal ++ " | Total: $" ++ show totalFinal
           )

-- ==============================================================================
-- FUNCIÓN PRINCIPAL DEL MOTOR DEDUCTIVO
-- ==============================================================================

procesarPedido :: [Producto] -> [Contenedor] -> Double -> [ItemPedido] -> DecisionLogistica
procesarPedido catalogo contenedores distanciaKm items =
    case validarPedidoCompleto catalogo items of
        Left errores ->
            let trazaErrores = map (\e -> "[ERROR VALIDACION] " ++ show e) errores
            in EnvioRechazado errores trazaErrores

        Right validos ->
            let (pesoTot, volTot) = calcularTotalesFisicos validos
                volMostrado       = redondearDecimales 4 volTot
                costoProd         = calcularCostoMercancia validos
                recargoKm         = calcularRecargoPorKm distanciaKm
                trazaInicial      =
                    [ "[OK] Validacion de stock, restricciones y compatibilidad superada."
                    , "[INFO] Carga total: " ++ printf "%.2f" pesoTot ++ " kg | Volumen: " ++ printf "%.4f" volMostrado ++ " m3."
                    , "[INFO] Recargo por distancia (" ++ show distanciaKm ++ " km): $" ++ show recargoKm
                    ]
                evaluaciones      = map (evaluarContenedorConTraza pesoTot volTot costoProd recargoKm) contenedores
                trazasCont        = map snd evaluaciones
                viables           = sort [ c | (Just c, _) <- evaluaciones ]
            in case viables of
                [] ->
                    let motivosCap = map (\c -> ExcedeCapacidadContenedor (contTipo c)) contenedores
                    in EnvioRechazado motivosCap (trazaInicial ++ trazasCont)
                opcionesOrdenadas ->
                    EnviosViables opcionesOrdenadas (trazaInicial ++ trazasCont)