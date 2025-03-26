data Path = L Path | R Path | E deriving Show

data Tree = Node Tree Tree | Leaf Int deriving Show

buildTree :: Int -> Int -> Tree
buildTree start end
    | start == end = Leaf start
    | otherwise = let mid = (start + end) `div` 2
                  in Node (buildTree start mid) (buildTree (mid + 1) end)

-- z128 :: Tree
-- z128 = buildTree 1 128


--variaveis de zarvores para não perder tempo
z4 :: Tree
z4 = Node (Node (Leaf 1) (Leaf 2)) (Node (Leaf 3) (Leaf 4))

z8 :: Tree
z8 = Node
                (Node
                     (Node (Leaf 1) (Leaf 2))
                     (Node (Leaf 3) (Leaf 4))
                )
                (Node
                    (Node (Leaf 5) (Leaf 6))
                    (Node (Leaf 7) (Leaf 8))
                )

z16 :: Tree
z16 = Node
                (Node
                     (Node
                          (Node (Leaf 1) (Leaf 2))
                          (Node (Leaf 3) (Leaf 4))
                     )
                     (Node
                          (Node (Leaf 5) (Leaf 6))
                          (Node (Leaf 7) (Leaf 8))
                     )
                )
                (Node
                     (Node
                          (Node (Leaf 9) (Leaf 10))
                          (Node (Leaf 11) (Leaf 12))
                     )
                     (Node
                          (Node (Leaf 13) (Leaf 14))
                          (Node (Leaf 15) (Leaf 16))
                     )
                )

z32 :: Tree
z32 = Node
    (Node
        (Node
            (Node
                (Node (Leaf 1) (Leaf 2))
                (Node (Leaf 3) (Leaf 4))
            )
            (Node
                (Node (Leaf 5) (Leaf 6))
                (Node (Leaf 7) (Leaf 8))
            )
        )
        (Node
            (Node
                (Node (Leaf 9) (Leaf 10))
                (Node (Leaf 11) (Leaf 12))
            )
            (Node
                (Node (Leaf 13) (Leaf 14))
                (Node (Leaf 15) (Leaf 16))
            )
        )
    )
    (Node
        (Node
            (Node
                (Node (Leaf 17) (Leaf 18))
                (Node (Leaf 19) (Leaf 20))
            )
            (Node
                (Node (Leaf 21) (Leaf 22))
                (Node (Leaf 23) (Leaf 24))
            )
        )
        (Node
            (Node
                (Node (Leaf 25) (Leaf 26))
                (Node (Leaf 27) (Leaf 28))
            )
            (Node
                (Node (Leaf 29) (Leaf 30))
                (Node (Leaf 31) (Leaf 32))
            )
        )
    )

z64 :: Tree
z64 = Node
    (Node
        (Node
            (Node
                (Node
                    (Node (Leaf 1) (Leaf 2))
                    (Node (Leaf 3) (Leaf 4))
                )
                (Node
                    (Node (Leaf 5) (Leaf 6))
                    (Node (Leaf 7) (Leaf 8))
                )
            )
            (Node
                (Node
                    (Node (Leaf 9) (Leaf 10))
                    (Node (Leaf 11) (Leaf 12))
                )
                (Node
                    (Node (Leaf 13) (Leaf 14))
                    (Node (Leaf 15) (Leaf 16))
                )
            )
        )
        (Node
            (Node
                (Node
                    (Node (Leaf 17) (Leaf 18))
                    (Node (Leaf 19) (Leaf 20))
                )
                (Node
                    (Node (Leaf 21) (Leaf 22))
                    (Node (Leaf 23) (Leaf 24))
                )
            )
            (Node
                (Node
                    (Node (Leaf 25) (Leaf 26))
                    (Node (Leaf 27) (Leaf 28))
                )
                (Node
                    (Node (Leaf 29) (Leaf 30))
                    (Node (Leaf 31) (Leaf 32))
                )
            )
        )
    )
    (Node
        (Node
            (Node
                (Node
                    (Node (Leaf 33) (Leaf 34))
                    (Node (Leaf 35) (Leaf 36))
                )
                (Node
                    (Node (Leaf 37) (Leaf 38))
                    (Node (Leaf 39) (Leaf 40))
                )
            )
            (Node
                (Node
                    (Node (Leaf 41) (Leaf 42))
                    (Node (Leaf 43) (Leaf 44))
                )
                (Node
                    (Node (Leaf 45) (Leaf 46))
                    (Node (Leaf 47) (Leaf 48))
                )
            )
        )
        (Node
            (Node
                (Node
                    (Node (Leaf 49) (Leaf 50))
                    (Node (Leaf 51) (Leaf 52))
                )
                (Node
                    (Node (Leaf 53) (Leaf 54))
                    (Node (Leaf 55) (Leaf 56))
                )
            )
            (Node
                (Node
                    (Node (Leaf 57) (Leaf 58))
                    (Node (Leaf 59) (Leaf 60))
                )
                (Node
                    (Node (Leaf 61) (Leaf 62))
                    (Node (Leaf 63) (Leaf 64))
                )
            )
        )
    )

z128 :: Tree
z128 = Node (Node (Node (Node (Node (Node (Node (Leaf 1) (Leaf 2)) (Node (Leaf 3) (Leaf 4))) (Node (Node (Leaf 5) (Leaf 6)) (Node (Leaf 7) (Leaf 8)))) (Node (Node (Node (Leaf 9) (Leaf 10)) (Node (Leaf 11) (Leaf 12))) (Node (Node (Leaf 13) (Leaf 14)) (Node (Leaf 15) (Leaf 16))))) (Node (Node (Node (Node (Leaf 17) (Leaf 18)) (Node (Leaf 19) (Leaf 20))) (Node (Node (Leaf 21) (Leaf 22)) (Node (Leaf 23) (Leaf 24)))) (Node (Node (Node (Leaf 25) (Leaf 26)) (Node (Leaf 27) (Leaf 28))) (Node (Node (Leaf 29) (Leaf 30)) (Node (Leaf 31) (Leaf 32)))))) (Node (Node (Node (Node (Node (Leaf 33) (Leaf 34)) (Node (Leaf 35) (Leaf 36))) (Node (Node (Leaf 37) (Leaf 38)) (Node (Leaf 39) (Leaf 40)))) (Node (Node (Node (Leaf 41) (Leaf 42)) (Node (Leaf 43) (Leaf 44))) (Node (Node (Leaf 45) (Leaf 46)) (Node (Leaf 47) (Leaf 48))))) (Node (Node (Node (Node (Leaf 49) (Leaf 50)) (Node (Leaf 51) (Leaf 52))) (Node (Node (Leaf 53) (Leaf 54)) (Node (Leaf 55) (Leaf 56)))) (Node (Node (Node (Leaf 57) (Leaf 58)) (Node (Leaf 59) (Leaf 60))) (Node (Node (Leaf 61) (Leaf 62)) (Node (Leaf 63) (Leaf 64))))))) (Node (Node (Node (Node (Node (Node (Leaf 65) (Leaf 66)) (Node (Leaf 67) (Leaf 68))) (Node (Node (Leaf 69) (Leaf 70)) (Node (Leaf 71) (Leaf 72)))) (Node (Node (Node (Leaf 73) (Leaf 74)) (Node (Leaf 75) (Leaf 76))) (Node (Node (Leaf 77) (Leaf 78)) (Node (Leaf 79) (Leaf 80))))) (Node (Node (Node (Node (Leaf 81) (Leaf 82)) (Node (Leaf 83) (Leaf 84))) (Node (Node (Leaf 85) (Leaf 86)) (Node (Leaf 87) (Leaf 88)))) (Node (Node (Node (Leaf 89) (Leaf 90)) (Node (Leaf 91) (Leaf 92))) (Node (Node (Leaf 93) (Leaf 94)) (Node (Leaf 95) (Leaf 96)))))) (Node (Node (Node (Node (Node (Leaf 97) (Leaf 98)) (Node (Leaf 99) (Leaf 100))) (Node (Node (Leaf 101) (Leaf 102)) (Node (Leaf 103) (Leaf 104)))) (Node (Node (Node (Leaf 105) (Leaf 106)) (Node (Leaf 107) (Leaf 108))) (Node (Node (Leaf 109) (Leaf 110)) (Node (Leaf 111) (Leaf 112))))) (Node (Node (Node (Node (Leaf 113) (Leaf 114)) (Node (Leaf 115) (Leaf 116))) (Node (Node (Leaf 117) (Leaf 118)) (Node (Leaf 119) (Leaf 120)))) (Node (Node (Node (Leaf 121) (Leaf 122)) (Node (Leaf 123) (Leaf 124))) (Node (Node (Leaf 125) (Leaf 126)) (Node (Leaf 127) (Leaf 128)))))))

tree16 :: Tree
tree16 = Node
    (Node
        (Node
            (Node (Leaf 1) (Leaf 1))
            (Node (Leaf 1) (Leaf 1)))
        (Node
            (Node (Leaf 2) (Leaf 2))
            (Node (Leaf 2) (Leaf 2))))
    (Node
        (Node
            (Node (Leaf 3) (Leaf 3))
            (Node (Leaf 3) (Leaf 3)))
        (Node
            (Node (Leaf 4) (Leaf 4))
            (Node (Leaf 4) (Leaf 4))
        ))
----------------- # funções de fato que vão resolver o problema # -----------------


--função para não ter que digitar tudo no terminal
r :: Tree -> [Tree]
r zarvore = rileaf (todoscaminhos zarvore) zarvore

--função que dado uma [path], ele retorna os valores para cada path da lista
rileaf :: [Path] -> Tree -> [Tree]
rileaf caminhos zarvore = map (\c -> walk (revertecaminho c E) zarvore) caminhos

--não será necessario provavelmente
revertecaminho :: Path         -> Path           -> Path
revertecaminho         E             a           = a
revertecaminho  (L restocaminho)     a           = revertecaminho restocaminho (L (a))
revertecaminho  (R restocaminho)     a           = revertecaminho restocaminho (R (a))

walk :: Path -> Tree -> Tree
walk (L p) (Node a b) = walk p a
walk (R p) (Node a b) = walk p b
walk p     tree       = tree

-- com certeza a função MAIS UTIL DE TODAS
-- essa funcao vai trasnformar tree em todos paths possiveis
todoscaminhos :: Tree -> [Path]
todoscaminhos (Leaf _) = [E]
todoscaminhos (Node left right) = map L (todoscaminhos left) ++ map R (todoscaminhos right)

tci :: Tree -> [Path]
tci (Leaf _) = [E]
tci (Node left right) = map L (tci left) ++ map R (tci right)

-- f :: 

-------------------------- # resolução suprema # --------------------------
-- vamos trocar [Path] por Tree pois vamos chamar uma função que retorna Tree e que usa [Path]


--recebe tree e retorna ela embaralhada
-- f :: Tree                        -> Tree 
-- f    (Leaf x)                     = Leaf x --1
-- f    (Node (Leaf a)(Leaf b))      = Node (Leaf a)(Leaf b)--2
-- f    (Node  a b)           = ff (Node a b)



-- ff :: Tree   -> Tree     

--essas duas primeiras é com finais de leaf... uma para 4 x 4 x4 x4 e outro para 8 x4x4x4 tendeu? e dai o outro tem q ser para cortar os ramos em menores que se encaixem nesses                                                                        -> Tree
-- vai cair para 8 32 128 ... e multiplicando por 4 assim por diante
-- ff    (Node(Node(Node (Leaf a) (Leaf aa))(Node (Leaf b) (Leaf bb)))(Node(Node (Leaf c) (Leaf cc))(Node (Leaf d) (Leaf dd))))                       = (Node(Node(Node a c)(Node b d))(Node(Node aa cc)(Node bb dd)))
-- vai cair para 4 16 64 256 ...
-- ff    (Node(Node (Leaf a) (Leaf b))(Node (Leaf c) (Leaf d)))   = Node(Node (Leaf a) (Leaf c))(Node (Leaf b) (Leaf d)) --4
-- ff    (Node(Node (Leaf a)(Leaf b))(Node (Leaf c)(Leaf d)))   = Node(Node (Leaf a)(Leaf c))(Node (Leaf b)(Leaf d)) --4
-- ff    (Node(Node(Node (Node a1 a2) (Node a3 a4))(Node (Node a5 a6) (Node a7 a8)))(Node(Node (Node a9 a10) (Node a11 a12))(Node (Node a13 a14) (Node a15 a16)))) 
--     = Node(Node(Node (Node a1 a2) (Node a3 a4))(Node (Node a5 a6) (Node a7 a8)))(Node(Node (Node a9 a10) (Node a11 a12))(Node (Node a13 a14) (Node a15 a16)))



-- ff (Node (Node (Node (Node (Leaf a1) (Leaf a2)) 
--                       (Node (Leaf a3) (Leaf a4))) 
--                (Node (Node (Leaf a5) (Leaf a6)) 
--                       (Node (Leaf a7) (Leaf a8)))) 
--         (Node (Node (Node (Leaf a9) (Leaf a10)) 
--                       (Node (Leaf a11) (Leaf a12))) 
--                (Node (Node (Leaf a13) (Leaf a14)) 
--                       (Node (Leaf a15) (Leaf a16)))))  =



-- data Tree =   Node Tree Tree 
            -- | Leaf Int deriving Show 






------------------- dps do excel ---------------
-- fff :: Tree -> Tree
-- fff    tree = invertecentro (organiza2 (organiza2 (organiza2 tree)))

-- ffff :: Tree -> Tree
-- ffff    tree = invertecentro (organiza2 (invertecentro (organiza2 (invertecentro tree))))

-- tes1 :: Tree -> Tree
-- tes1   tree = organiza4 (organiza2 tree)

invertecentro :: Tree -> Tree
invertecentro    (Node(Node a b)(Node c d))
                = Node (Node a c) (Node b d)

organiza2 :: Tree -> Tree
organiza2   (Node(Node (Leaf a)(Leaf b))(Node (Leaf c)(Leaf d)))
            = invertecentro (Node (Node (Leaf a) (Leaf b)) (Node (Leaf c) (Leaf d)))

organiza2   (Node(Node (Node a1 a2)(Node a3 a4))(Node (Node a5 a6)(Node a7 a8)))
            = Node (organiza2 (Node (Node a1 a3) (Node a5 a7))) (organiza2 (Node (Node a2 a4) (Node a6 a8)))
--caso seja >= 16. se encaixa para 16 32 64 etc
-- organiza4 :: Tree -> Tree
-- organiza4   (Node(Node (Node (Node a1 a2) (Node a3 a4))(Node (Node a5 a6) (Node a7 a8)))(Node (Node (Node a9 a10) (Node a11 a12))(Node (Node a13 a14) (Node a15 a16))))
--             = Node (organiza4 (Node (Node (Node a1 a5) (Node a9 a13)) (Node (Node a2 a6) (Node a10 a14)))) (organiza4 (Node (Node (Node a3 a7) (Node a11 a15)) (Node (Node a4 a8) (Node a12 a16))))
-- --caso seja 8
-- organiza4   (Node(Node(Node (Leaf a1)(Leaf a2))(Node (Leaf a3)(Leaf a4)))(Node(Node (Leaf a5)(Leaf a6))(Node (Leaf a7)(Leaf a8))))
--             = Node(Node(Node (Leaf a1)(Leaf a5))(Node (Leaf a3)(Leaf a7)))(Node(Node (Leaf a2)(Leaf a6))(Node (Leaf a4)(Leaf a8)))
--caso seja 4
-- organiza4   (Node(Node (Leaf a)(Leaf b))(Node (Leaf c)(Leaf d)))
--             = invertecentro (Node (Node (Leaf a) (Leaf b)) (Node (Leaf c) (Leaf d)))
-- --debugging
-- organiza4   tree = tree

--tirei mar 24
-- organiza4 :: Tree -> Tree
-- organiza4   (Node(Node (Node (Node a1 a2) (Node a3 a4))(Node (Node a5 a6) (Node a7 a8)))(Node (Node (Node a9 a10) (Node a11 a12))(Node (Node a13 a14) (Node a15 a16))))
--             = Node (organiza4 (Node (Node (Node a1 a5) (Node a9 a13)) (Node (Node a2 a6) (Node a10 a14)))) (organiza4 (Node (Node (Node a3 a7) (Node a11 a15)) (Node (Node a4 a8) (Node a12 a16))))





-- ff    (Node (Leaf a)(Leaf b))  (Node (Leaf c)(Leaf d))  = Node(Node (Leaf a)(Leaf c))(Node (Leaf b)(Leaf d))
-- ff    (Node (Node a aa)(Node b bb))  (Node (Node c cc)(Node d dd))  = Node (ff (Node a b)(Node c d))(ff (Node aa bb)(Node cc dd))
-- ff   ( Node(Node (Node a aa)(Node b bb))  (Node (Node c cc)(Node d dd)))

-- para ficar linear a parte da arvore é só ao inves de por a colocar leaf algumac coisa
--ip = impar ou par -> serve apra separar a arvore em posições impares ou pares. ou se preferir right or left.
-- f :: Tree -> Tree
-- f    a      = ip a a

-- ip :: Tree                           -> Tree                -> Tree 
-- ip    (Node (Leaf a) (Leaf b))       s           = Node (Leaf a) (Leaf b)
-- ip    (Node a b)      (Node ta tb)       = Node (ip a ta) (ip b tb)


--funçoes bemmmmmuteis e que separam esquerda direita
--z8 = Node (Node (Node (Leaf 1) (Leaf 3)) (Node (Leaf 2) (Leaf 4))) (Node (Node (Leaf 5) (Leaf 7)) (Node (Leaf 6) (Leaf 8)))
entraf :: Tree                                                        -> Tree
-- inverte centro de uma arvore de 4 valores
entraf    (Node(Node (Leaf a)(Leaf b))(Node (Leaf c)(Leaf d)))        = Node (Node (Leaf a) (Leaf c)) (Node (Leaf b) (Leaf d))
--
entraf    (Node (Node a b)  (Node aa bb) )                           = centroinvertido (entraf a) (entraf b)
-- entraf    (Node a  b )                            = entraf  (centroinvertido a b)
-- entraf   a =a

centroinvertido :: Tree                                -> Tree                               -> Tree
centroinvertido    (Node (Leaf a) (Leaf b))            (Node (Leaf c) (Leaf d))               =  Node     (Node (Leaf a)    (Leaf b))        (Node  (Leaf c) (Leaf d))
centroinvertido    (Node (Node a b)  (Node aa bb) )    (Node (Node c d) (Node cc dd) )        =  Node     (Node (Node  a b) (Node  c d))     (Node  (Node  aa bb) (Node  cc dd))
centroinvertido    (Node a b)            (Node c d)               =  Node     (Node a b )        (Node  c d)
-- centroinvertido a b = Node a b

f :: Tree                                -> Tree
f    (Node (Leaf a)(Leaf b))             = Node (Leaf a) (Leaf b)
f     (Node (Node a b)  (Node aa bb) )   = Node (Node (entraf a) (entraf b))  (Node (entraf aa) ( entraf bb))
-- f     a = a


--v de vitoria
v :: Tree -> Tree 
v    (Node (Node a b)  (Node aa bb) )  = Node  (e(Node  a  b)) (e(Node  aa bb))
-- v    (Node (Node a b)  (Node aa bb) ) =  Node (e(Node a b)) (e(Node aa bb))
v    t = t

-- v    (Node a b) = e (Node (v a) (v b))
-- v    a =a

--trabalhando aqui agora. novo recomeço u.u
e :: Tree -> Tree
-- e (Node(Node (Leaf a)(Leaf b))(Node (Leaf c)(Leaf d))) =  Node (Node (Leaf a) (Leaf b)) (Node (Leaf c) (Leaf d))
-- e (Node (Node a b)  (Node aa bb) )                     = invcentro(v (e (Node a b)))  (v(e (Node aa bb)))
e (Node (Node a b)  (Node aa bb) )                     = v(invcentro (e (Node a b))  (e (Node aa bb)))

-- e (Node (Node a b)  (Node aa bb) )                     = invcentro (e (Node (a) b))  (e (Node aa bb))
e a =a



invcentro :: Tree -> Tree -> Tree
--inverte grupo de 4
invcentro    (Node (Node a b)  (Node aa bb) )    (Node (Node c d) (Node cc dd) )        =  Node     (Node (Node  a b) (Node  c d))     (Node  (Node  aa bb) (Node  cc dd))
invcentro    (Node (Leaf a) (Leaf b))            (Node (Leaf c) (Leaf d))               =  Node     (Node (Leaf a)    (Leaf c))        (Node  (Leaf b) (Leaf d))
--inverte qualquer tipo de grupo
-- invcentro    a       b     = a





------------------------------ # lixinhos # ------------------------------
-- centroinvertido2   (Node  _ (Node a b) )    (Node  _ (Node c d) )                          =  Node     (Node (entraf a)  (entraf c))      (Node  (entraf b) (entraf d))
-- centroinvertido2 :: Tree          -> Tree            -> Tree 
-- centroinvertido2     (Node (Leaf a) (Leaf b))   (Node (Leaf c) (Leaf d)) = Node (Node (Leaf a) (Leaf b)) (Node (Leaf c) (Leaf d))
-- centroinvertido2    (Node (Node a b) _ )    (Node (Node c d) _ )        =  Node(entraf (Node  a c))(entraf (Node  b d))
-- centroinvertido2  (Node  (Leaf a) (Leaf b)) (Node (Leaf c) (Leaf d))  = Node (Node(Leaf a) (Leaf b))  (Node(Leaf c) (Leaf d))
-- centroinvertido  (Node  (Leaf a) (Leaf b)) (Node (Leaf c) (Leaf d))  = Node (Node(Leaf a) (Leaf b))  (Node(Leaf c) (Leaf d))
-- centroinvertido2     a              b                        = Node a b

-- data Tree =   Node Tree Tree 
            -- | Leaf Int deriving Show 



-- ff    (Node (Leaf a)(Leaf b))  (Node (Leaf c)(Leaf d))  = Node(Node (Leaf a)(Leaf b))(Node (Leaf c)(Leaf d))







-- data Path = L Path | R Path | E deriving Show


-- função necessaria para chamar função com mais variaveis
-- inv :: Tree         ->     Tree
-- inv    zarvore      =      inverter zarvore Leaf 0 

-- recursao
-- uma função que acesse a posição 
-- inverter :: Tree    -> Tree          ->  Tree
-- inverter   Node a b    novaarvore    = 
-- inverter   Leaf x      novaarvore    =   

-- inverter  zarvore      erovraz   = 

--lixinho q vou manter

treeToInt :: Tree -> [Int]
treeToInt (Leaf n) = [n]
treeToInt (Node a b) = treeToInt a ++ treeToInt b

caminho :: Path
caminho = (L (R (L (R (E)))))
caminh2 :: Path
caminh2 = (R (L (R (L (E)))))
caminh3 :: Path
caminh3 = (L (L (L (R (R (R (R (R (L (R (L (R (L (R (L (E))))))))))))))))

--lixinho
-- tc = todos os caminhos
-- tc :: Tree -> [Path]
-- tc (Leaf _) = [E]
-- tc (Node left right) = map L (tc left) ++ map R (tc right)

