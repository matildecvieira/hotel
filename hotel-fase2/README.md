# Gestão de Hotel — Programação Funcional (Haskell)

Projeto semestral em grupo (Matilde, Sofia e André). Este repositório contém a **Fase 2**: lógica de domínio, funções de ordem superior e tratamento de erros.

## Descrição

Sistema de gestão de um hotel: quartos, hóspedes, reservas e serviços extra. O núcleo é feito de funções puras (disponibilidade de quartos, estado das reservas, faturação, taxa de ocupação).

## Estrutura

```
hotel/
├── README.md
├── cabal.project
├── hotel.cabal
├── src/
│   ├── Model.hs        -- tipos: Quarto, Hospede, Reserva, ServicoExtra, Hotel
│   ├── Quartos.hs      -- funções sobre quartos
│   ├── Reservas.hs     -- regras das reservas e disponibilidade
│   ├── Faturacao.hs    -- custos, descontos, ocupação, receita
│   ├── Gestao.hs       -- operações do hotel e tratamento de erros
│   └── DadosTeste.hs   -- dados de demonstração
├── app/Main.hs         -- demonstração (IO)
├── test/Spec.hs        -- testes
└── docs/
```

## Modelo de domínio

- `TipoQuarto` (Single, Duplo, Familiar, Suite) e `EstadoReserva` (Pendente, Confirmada, CheckIn, CheckOut, Cancelada) — tipos algébricos.
- Records: `Hospede`, `Quarto`, `Reserva`, `ServicoExtra`, `Hotel`.
- Relações: `Reserva` refere `Hospede` e `Quarto` por id; `ServicoExtra` refere `Reserva`.
- As datas são números de dia (`type Dia = Int`); uma reserva ocupa `[entrada, saida)`.

## Compilar e executar

Requer GHC e Cabal

```
cabal build
cabal run hotel
cabal test
```

## Funcionalidades

- Criar, confirmar e cancelar reservas; check-in e check-out.
- Adicionar serviços extra; fatura por reserva e total por hóspede.
- Consultar quartos livres, quarto mais barato, ocupação e receita prevista.

## Funções de ordem superior e pipelines

A recursão explícita da Fase 1 foi substituída por `map`, `filter`, `any`, `find`, `foldr`, `sum`, `mapMaybe`, `sortOn` e composição. Em `Gestao`, `alterarReserva` recebe a alteração como função.

## Tratamento de erros

- `Maybe` nas procuras simples (ex.: `procurarQuarto`).
- `Either ErroHotel` nas operações de `Gestao`, para indicar a razão da falha.

## Dados de teste

- Casos normais: `hotelExemplo`.
- Casos limite: `hotelVazio`, `hotelLotado`.
- Situações de erro: testadas em `test/Spec.hs`.

## Arquitetura

Os módulos em `src/` são puros: cada operação devolve um hotel novo ou um erro. O `IO` fica em `app/Main.hs`.

## Fases

- Fase 1: modelo, estrutura, funções puras e recursivas, dados de teste.
- Fase 2: maioria da lógica de domínio, funções de ordem superior, `Maybe`/`Either`, mais dados de teste.
