module Cap3 where

-- Exercicio 3.1: Tipo Pergunta e Lógicas Booleanas
data Pergunta = Sim | Nao deriving (Show, Eq)

pergNum :: Pergunta -> Int
pergNum Nao = 0
pergNum Sim = 1

listPergs :: [Pergunta] -> [Int]
listPergs ps = [pergNum p | p <- ps]

and' :: Pergunta -> Pergunta -> Pergunta
and' Sim Sim = Sim
and' _ _ = Nao

or' :: Pergunta -> Pergunta -> Pergunta
or' Nao Nao = Nao
or' _ _ = Sim

not' :: Pergunta -> Pergunta
not' Sim = Nao
not' Nao = Sim

-- Exercicio 3.2: Tipo Temperatura e Conversões
data Temperatura = Celsius | Farenheit | Kelvin deriving (Show, Eq)

converterCelsius :: Double -> Temperatura -> Double
converterCelsius v Celsius = v
converterCelsius v Farenheit = (v - 32) / 1.8
converterCelsius v Kelvin = v - 273.15

converterKelvin :: Double -> Temperatura -> Double
converterKelvin v Kelvin = v
converterKelvin v Celsius = v + 273.15
converterKelvin v Farenheit = (v - 32) * 5/9 + 273.15

converterFarenheit :: Double -> Temperatura -> Double
converterFarenheit v Farenheit = v
converterFarenheit v Celsius = v * 1.8 + 32
converterFarenheit v Kelvin = (v - 273.15) * 1.8 + 32

-- Exercicio 3.3: Jogo de Pedra, Papel e Tesoura
data Jogada = Pedra | Papel | Tesoura deriving (Show, Eq)
data Resultado = VitoriaJ1 | VitoriaJ2 | Empate deriving (Show, Eq)

partida :: Jogada -> Jogada -> Resultado
partida j1 j2 | j1 == j2 = Empate
partida Pedra Tesoura = VitoriaJ1
partida Papel Pedra = VitoriaJ1
partida Tesoura Papel = VitoriaJ1
partida _ _ = VitoriaJ2

-- Exercicio 3.6: Tipo Mês e Estações do Ano
data Mes = Jan | Fev | Mar | Abr | Mai | Jun | Jul | Ago | Set | Out | Nov | Dez deriving (Show, Eq, Enum)
data Hemisferio = Norte | Sul deriving (Show, Eq)
data Estacao = Verao | Outono | Inverno | Primavera deriving (Show, Eq)

checaFim :: Mes -> Int
checaFim Fev = 28
checaFim Abr = 30
checaFim Jun = 30
checaFim Set = 30
checaFim Nov = 30
checaFim _ = 31

prox :: Mes -> Mes
prox Dez = Jan
prox m = succ m

estacao :: Mes -> Hemisferio -> Estacao
estacao m Sul
  | m `elem` [Dez, Jan, Fev] = Verao
  | m `elem` [Mar, Abr, Mai] = Outono
  | m `elem` [Jun, Jul, Ago] = Inverno
  | otherwise = Primavera
estacao m Norte
  | m `elem` [Dez, Jan, Fev] = Inverno
  | m `elem` [Mar, Abr, Mai] = Primavera
  | m `elem` [Jun, Jul, Ago] = Verao
  | otherwise = Outono

-- Exercicio 3.11: Tipo Binário e Operações Lógicas (Funcao)
data Binario = Zero | Um deriving (Show, Eq)
data Funcao = Soma2 | Maior | Menor | Mult2 deriving (Show, Eq)

aplicar :: Funcao -> Binario -> Binario -> Binario
aplicar Soma2 Um Um = Zero 
aplicar Soma2 Zero x = x
aplicar Soma2 x Zero = x
aplicar Maior Um _ = Um
aplicar Maior _ Um = Um
aplicar Maior _ _ = Zero
aplicar Menor Zero _ = Zero
aplicar Menor _ Zero = Zero
aplicar Menor _ _ = Um
aplicar Mult2 Um Um = Um
aplicar Mult2 _ _ = Zero