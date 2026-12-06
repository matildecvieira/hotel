-- | Calculo de faturacao e ocupacao.
module Faturacao
  ( descontoPorNoites
  , custoEstadia
  , totalServicos
  , totalFatura
  , ocupados
  , taxaOcupacao
  , receitaPrevista
  ) where

import Data.Maybe (mapMaybe)

import Model
import Quartos (contarQuartos, procurarQuarto)
import Reservas (ativa, noites)

-- | Desconto (fracao) conforme a duracao da estadia.
descontoPorNoites :: Int -> Double
descontoPorNoites n
  | n >= 7    = 0.10
  | n >= 3    = 0.05
  | otherwise = 0

-- | Custo do alojamento (com desconto por duracao).
custoEstadia :: Quarto -> Reserva -> Double
custoEstadia q r = base * (1 - descontoPorNoites n)
  where
    n    = noites r
    base = precoNoite q * fromIntegral n

-- | Soma dos servicos extra de uma reserva.
totalServicos :: Int -> [ServicoExtra] -> Double
totalServicos rid = sum . map custo . filter ((== rid) . servicoReserva)

-- | Fatura final: alojamento + servicos extra.
totalFatura :: Quarto -> Reserva -> [ServicoExtra] -> Double
totalFatura q r ss = custoEstadia q r + totalServicos (reservaId r) ss

-- | Numero de quartos ocupados num dado dia (cada reserva ocupa um quarto).
ocupados :: Dia -> [Reserva] -> Int
ocupados d = length . filter noDia
  where noDia r = ativa r && entrada r <= d && d < saida r

-- | Taxa de ocupacao (0 a 1) num dado dia.
taxaOcupacao :: Dia -> [Quarto] -> [Reserva] -> Double
taxaOcupacao _ [] _ = 0
taxaOcupacao d qs rs =
  fromIntegral (ocupados d rs) / fromIntegral (contarQuartos qs)

-- | Receita prevista de alojamento (todas as reservas nao canceladas).
receitaPrevista :: [Quarto] -> [Reserva] -> Double
receitaPrevista qs = sum . mapMaybe valor . filter ((/= Cancelada) . estado)
  where
    valor r = fmap (`custoEstadia` r) (procurarQuarto (reservaQuarto r) qs)
