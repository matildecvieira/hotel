-- | Logica de gestao do hotel: funcoes puras com erros explicitos.
--
-- Nenhuma funcao altera o hotel: cada operacao devolve um hotel novo
-- ('Right') ou a razao da falha ('Left').
module Gestao
  ( ErroHotel (..)
  , mensagemErro
  , obterQuarto
  , obterHospede
  , obterReserva
  , criarReserva
  , confirmarReserva
  , fazerCheckIn
  , fazerCheckOut
  , cancelarReserva
  , adicionarServico
  , faturaDaReserva
  , numerosLivres
  , totalPorHospede
  ) where

import Data.List (find)

import Faturacao
import Model
import Quartos
import Reservas

-- | Situacoes de erro do dominio.
data ErroHotel
  = QuartoInexistente Int
  | HospedeInexistente Int
  | ReservaInexistente Int
  | DatasInvalidas Int Int
  | NumeroPessoasInvalido Int
  | CapacidadeExcedida Int Int   -- ^ pedidas, maximo
  | QuartoOcupado Int
  | TransicaoInvalida Int        -- ^ identificador da reserva
  | ServicoInvalido
  deriving (Eq, Show)

-- | Texto para mostrar ao utilizador.
mensagemErro :: ErroHotel -> String
mensagemErro (QuartoInexistente n)     = "Nao existe o quarto " ++ show n
mensagemErro (HospedeInexistente n)    = "Nao existe o hospede " ++ show n
mensagemErro (ReservaInexistente n)    = "Nao existe a reserva " ++ show n
mensagemErro (DatasInvalidas e s)      = "Datas invalidas: " ++ show e ++ " a " ++ show s
mensagemErro (NumeroPessoasInvalido n) = "Numero de pessoas invalido: " ++ show n
mensagemErro (CapacidadeExcedida n m)  =
  "Capacidade excedida: " ++ show n ++ " pessoas, maximo " ++ show m
mensagemErro (QuartoOcupado n)         = "O quarto " ++ show n ++ " esta ocupado nessas datas"
mensagemErro (TransicaoInvalida n)     = "Operacao nao permitida no estado da reserva " ++ show n
mensagemErro ServicoInvalido           = "Servico sem descricao ou com valor nao positivo"

-- | Converte um 'Maybe' num 'Either' com o erro indicado.
ouErro :: e -> Maybe a -> Either e a
ouErro e = maybe (Left e) Right

-- | Falha com o erro se a condicao for falsa.
exigir :: Bool -> e -> Either e ()
exigir True  _ = Right ()
exigir False e = Left e

-- | Identificador seguinte (1 se a lista estiver vazia).
proximoId :: (a -> Int) -> [a] -> Int
proximoId f = (+ 1) . foldr (max . f) 0

obterQuarto :: Int -> Hotel -> Either ErroHotel Quarto
obterQuarto n = ouErro (QuartoInexistente n) . procurarQuarto n . quartos

obterHospede :: Int -> Hotel -> Either ErroHotel Hospede
obterHospede n = ouErro (HospedeInexistente n) . find ((== n) . hospedeId) . hospedes

obterReserva :: Int -> Hotel -> Either ErroHotel Reserva
obterReserva n = ouErro (ReservaInexistente n) . find ((== n) . reservaId) . reservas

-- | Cria uma reserva pendente, depois de validar todos os dados.
criarReserva :: Int -> Int -> Dia -> Dia -> Int -> Hotel -> Either ErroHotel Hotel
criarReserva hid qid e s n h = do
  _ <- obterHospede hid h
  q <- obterQuarto qid h
  exigir (e > 0 && s > e) (DatasInvalidas e s)
  exigir (n > 0) (NumeroPessoasInvalido n)
  let maximo = capacidade (tipo q)
  exigir (n <= maximo) (CapacidadeExcedida n maximo)
  exigir (quartoLivre qid e s (reservas h)) (QuartoOcupado qid)
  let nova = Reserva (proximoId reservaId (reservas h)) hid qid e s n Pendente
  Right h { reservas = reservas h ++ [nova] }

-- | Aplica uma alteracao (que pode falhar) a uma reserva.
alterarReserva :: (Reserva -> Maybe Reserva) -> Int -> Hotel -> Either ErroHotel Hotel
alterarReserva f n h = do
  r    <- obterReserva n h
  nova <- ouErro (TransicaoInvalida n) (f r)
  let trocar x = if reservaId x == n then nova else x
  Right h { reservas = map trocar (reservas h) }

-- | Passa a reserva para o estado indicado, se for o seguinte.
avancarPara :: EstadoReserva -> Reserva -> Maybe Reserva
avancarPara destino r
  | proximoEstado (estado r) == Just destino = Just r { estado = destino }
  | otherwise                                = Nothing

confirmarReserva, fazerCheckIn, fazerCheckOut, cancelarReserva
  :: Int -> Hotel -> Either ErroHotel Hotel
confirmarReserva = alterarReserva (avancarPara Confirmada)
fazerCheckIn     = alterarReserva (avancarPara CheckIn)
fazerCheckOut    = alterarReserva (avancarPara CheckOut)
cancelarReserva  = alterarReserva cancelar

-- | Acrescenta um servico extra a uma reserva ainda em curso.
adicionarServico :: Int -> String -> Double -> Hotel -> Either ErroHotel Hotel
adicionarServico n texto valor h = do
  r <- obterReserva n h
  exigir (ativa r) (TransicaoInvalida n)
  exigir (not (null texto) && valor > 0) ServicoInvalido
  let novo = ServicoExtra (proximoId servicoId (servicos h)) n texto valor
  Right h { servicos = servicos h ++ [novo] }

-- | Total a pagar por uma reserva (as canceladas nao tem fatura).
faturaDaReserva :: Int -> Hotel -> Either ErroHotel Double
faturaDaReserva n h = do
  r <- obterReserva n h
  exigir (estado r /= Cancelada) (TransicaoInvalida n)
  q <- obterQuarto (reservaQuarto r) h
  Right (totalFatura q r (servicos h))

-- | Numeros dos quartos livres num intervalo.
numerosLivres :: Dia -> Dia -> Hotel -> Either ErroHotel [Int]
numerosLivres e s h = do
  exigir (e > 0 && s > e) (DatasInvalidas e s)
  Right (map numero (quartosLivres e s (quartos h) (reservas h)))

-- | Total das faturas nao canceladas de um hospede.
totalPorHospede :: Int -> Hotel -> Either ErroHotel Double
totalPorHospede hid h = do
  _ <- obterHospede hid h
  let ids = map reservaId
          . filter ((/= Cancelada) . estado)
          . reservasDoHospede hid
          $ reservas h
  fmap sum (mapM (`faturaDaReserva` h) ids)
