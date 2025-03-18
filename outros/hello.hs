--null
-- data Null = Null 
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
data ValorLista = Nat Nat | Nada deriving Show -- da para passar o null para o nat ao inves de criar isso aqui
data Lista = ValorLista ValorLista | L Lista Lista deriving Show
--o ideal é que fosse o sequinte 
--(ValorLista Nada)                               que é o vazio []
--(ValorLista (Nat 1))                            com um valor [1] 
--(L (ValorLista (Nat 1)) (ValorLista (Nat 2))    com valor [1,2]

listatesteum :: Lista
listatesteum =  L (ValorLista (Nat (itn 1))) (L (ValorLista (Nat(itn 3))) (ValorLista (Nat(itn 2))))

listatestedois :: Lista
listatestedois =  ValorLista Nada

posicaolista :: Lista -> Nat -> Int
posicaolista (L a b) (Suc n) = posicaolista b n --até encontrar a posição
posicaolista (L (ValorLista (Nat a)) b)  N_0 = nti a --caso não seja a ultima posição a desejada
posicaolista (ValorLista (Nat a)) N_0 = nti a -- caso seja a ultima posicao

---------------------------------------------
--tem como seguir dois caminhos aqui. o primeiro é criar um datatype de null e um data tipe de lista que ja vem null e dai mais um que fosse com
--caracteristicas de array. 

--a segunda opcao e pior é a q eu vou seguir. eu vou criar uma forma que na função você possa organizar a lista como está. 
---------------------------------------------

data Array =  A Array Array | V Nat deriving Show

-- arrays para teste 
arraytesteum :: Array
arraytesteum =  A (V (itn 1)) (A (V (itn 3)) (V(itn 2)))

arraytestedois :: Array
arraytestedois =  A (V (itn 1)) (V(itn 2))

arraytestetres :: Array
arraytestetres = A(V (itn 5)) (A(V (itn 4)) (A(V (itn 3)) (A(V (itn 2)) (A(V (itn 1)) (V (itn 0)) ))))

-- arraytestedois :: Array
-- arraytestedois =  
--fim array teste

--função de posição de array na posição n ( não tratei caso escolha uma posição inexistente)
posicaon :: Array -> Nat -> Int
posicaon (A a b) (Suc n) = posicaon b n --até encontrar a posição
posicaon (A (V a) b)  N_0 = nti a --caso não seja a ultima posição a desejada
posicaon (V a) N_0 = nti a -- caso seja a ultima posicao

main :: IO ()
main = print  listatestedois
---------------------------------------------

-- exemplotres é esse (A(V (itn 5)) (A(V (itn 4)) (A(V (itn 3)) (A(V (itn 2)) (A(V (itn 1)) (V (itn 0)) ))))))  
-- (A(V 5) (A(V 4) (A (V 3) (V 0) ) ) )
-- primeiraposicao :: Array -> Nat
-- primeiraposicao (A (V a) (A (V b) (V c))) = a

-- segundaposicao :: Array -> Nat
-- segundaposicao (A a (A (V b) c)) = b -- mesma coisa->  segundaposicao (A (V a) (A (V b) (V c))) = b

-- terceiraposicao :: Array -> Nat
-- terceiraposicao (A (V a) (A (V b) (V c))) = c
---------------------------------------------










-- data Array =  Array Nat Nat deriving Show
-- (Suc(Suc N_0))

-- --Função divisão Inicio
-- mydiv :: Nat -> Nat ->   Nat 
-- -- mydiv    a           N_0        = "não existe"
-- mydiv    a           b          =  ( d a b b N_0 )


-- d :: Nat ->       Nat ->        Nat  ->          Nat  ->            Nat 
-- d   (Suc a)       (Suc b)       bb               n                = (d a b bb n)
-- d   a             N_0           bb               n                = ( d a bb bb (Suc n))
-- d   N_0           b             bb               n                = n
-- --Função divisão Fim


-- -- Função fatorial
-- fat :: Nat -> Nat
-- fat (Suc N_0) = (Suc N_0)
-- fat (Suc a) = (times (Suc a) (fat a))


-- -- Função multiplicação

-- times :: Nat -> Nat -> Nat 
-- times (Suc x) y = (soma y (times x y))
-- times N_0     y = N_0


-- -- Função soma
-- soma :: Nat -> Nat -> Nat 
-- soma         x         (Suc y) = (soma (Suc x) y )
-- soma         x         N_0             = x



