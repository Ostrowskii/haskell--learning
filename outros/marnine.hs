import Distribution.FieldGrammar (List)
--representa numeros naturais
data Nat = N_0 | Suc Nat deriving (Show, Eq)

--traducao de numeros para numeros
nti :: Nat -> Int
nti N_0 = 0
nti (Suc n) = 1 + nti n

-- Converte Int para Nat
itn :: Int -> Nat
itn 0 = N_0
itn n | n > 0 = Suc (itn (n - 1))
             | otherwise = error "Número negativo não pode ser convertido para Nat"
---------------------------------------------
-- novo modelo taelin
-- (ValorLista Nada)                                      que é o vazio [nada]
-- (L (ValorLista (Nat 1)) (ValorLista (Nat 2) Nada)      com um ou mais [1,2 nada] [1 nada]
---------------------------------------------
-- visualização 
-- exemplo de uma lista
-- (Nada)           ->  []
-- (L 1 Nada)       ->  [1]
-- (L 1 (L 2 Nada)) ->  [1,2]


-- desafio:
-- [OK] entender isso
-- [OK] construir algumas listas de exemplo: [1,2,3], [7,7,7], [112,97,105,97]
-- implementar uma função que dobra todos os elementos de uma lista
-- boa sorte

-- (L 1 (L 2 (L 3 Nada)))             ->  [1,2,3]
-- (L 7 (L 7 (L 7 Nada)))             ->  [7,7,7]
-- (L 112 (L 97 (L 105 (L 97 Nada)))) ->  [112,97,105,97]

---------------------------------------------

data Lista = Nada | L Nat Lista deriving Show

exlistaum :: Lista
exlistaum = L (itn 1) (L (itn 2) (L (itn 3) Nada))
exlistadois :: Lista
exlistadois = L (itn 7) (L (itn 7) (L (itn 7) Nada))
exlistatres :: Lista
exlistatres = L (itn 117) (L (itn 97) (L (itn 105) (L (itn 97) Nada)))

exlistanada :: Lista
exlistanada = Nada

---------------------------------------------
dobrarlista :: Lista -> Lista
dobrarlista   (L a b) =  L (double a) (dobrarlista b)
dobrarlista    Nada = Nada

double :: Nat -> Nat
double N_0 = N_0
double (Suc x) = Suc (Suc (double x))
---------------------------------------------

-- inverterlista :: Lista -> Lista
-- inverterlista    a  = il a Nada


-- il :: Lista -> Lista -> Lista 
-- il   (L a b) listanova =  il b (L a listanova)
-- il   Nada    listanova = listanova

---------------------------------------------
-- lixo

-- dl   (L a b) Nada =  dl b (L (double a) Nada)
-- dl   (L a b) (L listanova Nada) =  dl b (L listanova (L(double a) Nada))

--ghci marnine.hs



-- dobrarlista    (L a Nada) = Nada
-- dobrarlista    (L a b)  = dobrarlista ()

-- dl :: Lista -> Lista-> Lista
-- dl   (L a b) listanova =  dl b (L (double a) listanova)
-- dl   Nada    listanova =  inverterlista listanova

-- dobrarlista   (L a b) = dl (L a b)


-- dl :: Lista -> Lista
-- dl (L a b) =  L (double a) (dl b)
-- dl Nada = Nada