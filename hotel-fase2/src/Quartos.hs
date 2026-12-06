-- | Operacoes sobre quartos (funcoes puras e de ordem superior).
module Quartos
  ( capacidade
  , procurarQuarto
  , quartosDoTipo
  , contarQuartos
  , somaPrecos
  , precoMedio
  , quartosComCapacidade
  , ordenarPorPreco
  , quartoMaisBarato
  ) where

import Data.List (find, sortOn)
import Data.Maybe (listToMaybe)

import Model

-- | Numero maximo de pessoas por tipo de quarto.
capacidade :: TipoQuarto -> Int
capacidade Single   = 1
capacidade Duplo    = 2
capacidade Suite    = 3
capacidade Familiar = 4

-- | Procura um quarto pelo identificador.
procurarQuarto :: Int -> [Quarto] -> Maybe Quarto
procurarQuarto n = find ((== n) . quartoId)

-- | Quartos de um determinado tipo.
quartosDoTipo :: TipoQuarto -> [Quarto] -> [Quarto]
quartosDoTipo t = filter ((== t) . tipo)

-- | Numero de quartos.
contarQuartos :: [Quarto] -> Int
contarQuartos = length

-- | Soma dos precos por noite.
somaPrecos :: [Quarto] -> Double
somaPrecos = foldr ((+) . precoNoite) 0

-- | Preco medio por noite; 'Nothing' se nao ha quartos.
precoMedio :: [Quarto] -> Maybe Double
precoMedio [] = Nothing
precoMedio qs = Just (somaPrecos qs / fromIntegral (contarQuartos qs))

-- | Quartos onde cabem pelo menos n pessoas.
quartosComCapacidade :: Int -> [Quarto] -> [Quarto]
quartosComCapacidade n = filter ((>= n) . capacidade . tipo)

-- | Quartos do mais barato para o mais caro.
ordenarPorPreco :: [Quarto] -> [Quarto]
ordenarPorPreco = sortOn precoNoite

-- | Quarto mais barato para n pessoas, se existir.
quartoMaisBarato :: Int -> [Quarto] -> Maybe Quarto
quartoMaisBarato n = listToMaybe . ordenarPorPreco . quartosComCapacidade n
