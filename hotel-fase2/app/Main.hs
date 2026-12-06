-- | Camada de IO: apenas mostra resultados; a logica esta nos modulos puros.
module Main (main) where

import DadosTeste
import Faturacao
import Gestao
import Model
import Quartos

-- | Mostra o resultado de uma operacao ou a mensagem de erro.
mostrar :: String -> (a -> String) -> Either ErroHotel a -> IO ()
mostrar titulo formatar resultado =
  putStrLn (titulo ++ ": " ++ either (("ERRO - " ++) . mensagemErro) formatar resultado)

main :: IO ()
main = do
  let h = hotelExemplo
  putStrLn "=== Gestao de Hotel - demonstracao Fase 2 ==="
  putStrLn ("Quartos: " ++ show (contarQuartos (quartos h)))
  putStrLn ("Preco medio/noite: " ++ maybe "sem quartos" show (precoMedio (quartos h)))
  putStrLn ("Taxa de ocupacao no dia 12: " ++ show (taxaOcupacao 12 (quartos h) (reservas h)))
  putStrLn ("Receita prevista: " ++ show (receitaPrevista (quartos h) (reservas h)))
  mostrar "Quartos livres dias 12-14" show (numerosLivres 12 14 h)

  putStrLn "\n--- Casos normais ---"
  mostrar "Fatura da reserva 2" show (faturaDaReserva 2 h)
  mostrar "Total do hospede 1" show (totalPorHospede 1 h)
  mostrar "Reservar, confirmar, check-in e fatura" show
    (criarReserva 1 4 25 27 2 h
       >>= confirmarReserva 5
       >>= fazerCheckIn 5
       >>= adicionarServico 5 "Jantar" 45
       >>= faturaDaReserva 5)

  putStrLn "\n--- Situacoes de erro ---"
  let ok = const "feito"
  mostrar "Quarto inexistente" ok (criarReserva 1 99 1 2 1 h)
  mostrar "Quarto ocupado" ok (criarReserva 1 3 11 12 2 h)
  mostrar "Pessoas a mais" ok (criarReserva 1 1 25 26 3 h)
  mostrar "Check-in sem confirmar" ok (fazerCheckIn 3 h)
  mostrar "Hotel vazio" ok (criarReserva 1 1 1 2 1 hotelVazio)
