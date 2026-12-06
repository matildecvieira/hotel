module Main (main) where

import System.Exit (exitFailure, exitSuccess)

import DadosTeste
import Faturacao
import Gestao
import Model
import Quartos
import Reservas

quase :: Double -> Double -> Bool
quase a b = abs (a - b) < 0.001

r1, r2, r3, r4 :: Reserva
r1 = reservasExemplo !! 0
r2 = reservasExemplo !! 1
r3 = reservasExemplo !! 2
r4 = reservasExemplo !! 3

quarto3, quarto6 :: Quarto
quarto3 = quartosExemplo !! 2
quarto6 = quartosExemplo !! 5

-- | Erro devolvido por uma operacao, se falhou.
erroDe :: Either ErroHotel a -> Maybe ErroHotel
erroDe = either Just (const Nothing)

sucesso :: Either ErroHotel a -> Bool
sucesso = either (const False) (const True)

h0 :: Hotel
h0 = hotelExemplo

testes :: [(String, Bool)]
testes =
  [ ("capacidade Suite = 3", capacidade Suite == 3)
  , ("procurarQuarto existente", fmap numero (procurarQuarto 6 quartosExemplo) == Just 301)
  , ("procurarQuarto inexistente", procurarQuarto 99 quartosExemplo == Nothing)
  , ("quartosDoTipo Duplo", length (quartosDoTipo Duplo quartosExemplo) == 2)
  , ("contarQuartos", contarQuartos quartosExemplo == 6)
  , ("precoMedio", maybe False (quase (520 / 6)) (precoMedio quartosExemplo))
  , ("precoMedio lista vazia", precoMedio [] == Nothing)
  , ("noites r1", noites r1 == 3)
  , ("noites r2", noites r2 == 7)
  , ("ativa Cancelada", not (ativa r4))
  , ("ativa Confirmada", ativa r1)
  , ("sobrepoe: saida = entrada nao sobrepoe", not (sobrepoe 13 15 r1))
  , ("sobrepoe: intervalo cruzado", sobrepoe 12 14 r1)
  , ("quartoLivre ocupado", not (quartoLivre 3 12 14 reservasExemplo))
  , ("quartoLivre com reserva cancelada", quartoLivre 1 20 22 reservasExemplo)
  , ("quartoLivre no dia da saida", quartoLivre 3 13 15 [r1, r2])
  , ("quartosLivres 12-14", length (quartosLivres 12 14 quartosExemplo reservasExemplo) == 4)
  , ("reservasDoHospede 1", length (reservasDoHospede 1 reservasExemplo) == 2)
  , ("proximoEstado Pendente", proximoEstado Pendente == Just Confirmada)
  , ("proximoEstado CheckOut", proximoEstado CheckOut == Nothing)
  , ("cancelar Confirmada", fmap estado (cancelar r1) == Just Cancelada)
  , ("cancelar CheckIn falha", cancelar r2 == Nothing)
  , ("desconto 2 noites", quase (descontoPorNoites 2) 0)
  , ("desconto 3 noites", quase (descontoPorNoites 3) 0.05)
  , ("desconto 7 noites", quase (descontoPorNoites 7) 0.10)
  , ("custoEstadia r1", quase (custoEstadia quarto3 r1) 228)
  , ("custoEstadia r2", quase (custoEstadia quarto6 r2) 945)
  , ("totalServicos reserva 2", quase (totalServicos 2 servicosExemplo) 105)
  , ("totalServicos sem servicos", quase (totalServicos 4 servicosExemplo) 0)
  , ("totalFatura r2", quase (totalFatura quarto6 r2 servicosExemplo) 1050)
  , ("ocupados dia 12", ocupados 12 reservasExemplo == 2)
  , ("taxaOcupacao dia 12", quase (taxaOcupacao 12 quartosExemplo reservasExemplo) (2 / 6))
  , ("taxaOcupacao sem quartos", quase (taxaOcupacao 12 [] reservasExemplo) 0)
  , ("receitaPrevista", quase (receitaPrevista quartosExemplo reservasExemplo) 1333)
  , ("reserva r3 pendente", estado r3 == Pendente)
  -- Fase 2: quartos
  , ("quartosComCapacidade 3", map numero (quartosComCapacidade 3 quartosExemplo) == [202, 301])
  , ("quartoMaisBarato 2 pessoas", fmap numero (quartoMaisBarato 2 quartosExemplo) == Just 103)
  , ("quartoMaisBarato impossivel", quartoMaisBarato 5 quartosExemplo == Nothing)
  , ("somaPrecos lista vazia", quase (somaPrecos []) 0)
  -- Fase 2: casos normais
  , ("criarReserva valida", sucesso (criarReserva 1 4 25 27 2 h0))
  , ("nova reserva tem id 5", sucesso (criarReserva 1 4 25 27 2 h0 >>= obterReserva 5))
  , ("confirmar pendente", sucesso (confirmarReserva 3 h0))
  , ("check-in apos confirmar", sucesso (confirmarReserva 3 h0 >>= fazerCheckIn 3))
  , ("check-out apos check-in", sucesso (fazerCheckOut 2 h0))
  , ("cancelar reserva confirmada",
      either (const False) ((== Cancelada) . estado) (cancelarReserva 1 h0 >>= obterReserva 1))
  , ("adicionar servico soma na fatura",
      either (const False) (quase 1070) (adicionarServico 2 "Bar" 20 h0 >>= faturaDaReserva 2))
  , ("totalPorHospede 1", either (const False) (quase 252) (totalPorHospede 1 h0))
  -- Fase 2: casos limite
  , ("entrada no dia da saida", sucesso (criarReserva 1 3 15 16 2 h0))
  , ("pessoas igual a capacidade", sucesso (criarReserva 1 6 25 26 3 h0))
  , ("primeira reserva num hotel sem reservas",
      sucesso (criarReserva 1 1 1 2 1 (Hotel quartosExemplo hospedesExemplo [] [])
               >>= obterReserva 1))
  , ("hotel lotado sem quartos livres", fmap null (numerosLivres 5 6 hotelLotado) == Right True)
  -- Fase 2: situacoes de erro
  , ("hospede inexistente", erroDe (criarReserva 9 1 1 2 1 h0) == Just (HospedeInexistente 9))
  , ("quarto inexistente", erroDe (criarReserva 1 99 1 2 1 h0) == Just (QuartoInexistente 99))
  , ("hotel vazio", erroDe (criarReserva 1 1 1 2 1 hotelVazio) == Just (HospedeInexistente 1))
  , ("saida igual a entrada", erroDe (criarReserva 1 1 5 5 1 h0) == Just (DatasInvalidas 5 5))
  , ("zero pessoas", erroDe (criarReserva 1 1 1 2 0 h0) == Just (NumeroPessoasInvalido 0))
  , ("capacidade excedida", erroDe (criarReserva 1 1 1 2 2 h0) == Just (CapacidadeExcedida 2 1))
  , ("quarto ocupado", erroDe (criarReserva 1 1 5 6 1 hotelLotado) == Just (QuartoOcupado 1))
  , ("reserva inexistente", erroDe (cancelarReserva 99 h0) == Just (ReservaInexistente 99))
  , ("check-in sem confirmar", erroDe (fazerCheckIn 3 h0) == Just (TransicaoInvalida 3))
  , ("cancelar apos check-in", erroDe (cancelarReserva 2 h0) == Just (TransicaoInvalida 2))
  , ("servico em reserva cancelada",
      erroDe (adicionarServico 4 "Spa" 10 h0) == Just (TransicaoInvalida 4))
  , ("servico com valor negativo",
      erroDe (adicionarServico 2 "Spa" (-1) h0) == Just ServicoInvalido)
  , ("fatura de reserva cancelada", erroDe (faturaDaReserva 4 h0) == Just (TransicaoInvalida 4))
  , ("intervalo invalido", erroDe (numerosLivres 8 3 h0) == Just (DatasInvalidas 8 3))
  ]

main :: IO ()
main = do
  let falhas = [nome | (nome, ok) <- testes, not ok]
  mapM_ (\(nome, ok) -> putStrLn ((if ok then "[ok]   " else "[FAIL] ") ++ nome)) testes
  if null falhas
    then putStrLn "Todos os testes passaram." >> exitSuccess
    else putStrLn ("Falharam: " ++ show (length falhas)) >> exitFailure
