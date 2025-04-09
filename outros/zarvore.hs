data Path = L Path | R Path | E deriving Show

data Tree = Node Tree Tree | Leaf Int deriving Show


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
z64 = Node (Node (Node (Node (Node (Node (Leaf 1) (Leaf 2)) (Node (Leaf 3) (Leaf 4))) (Node (Node (Leaf 5) (Leaf 6)) (Node (Leaf 7) (Leaf 8)))) (Node (Node (Node (Leaf 9) (Leaf 10)) (Node (Leaf 11) (Leaf 12))) (Node (Node (Leaf 13) (Leaf 14)) (Node (Leaf 15) (Leaf 16))))) (Node (Node (Node (Node (Leaf 17) (Leaf 18)) (Node (Leaf 19) (Leaf 20))) (Node (Node (Leaf 21) (Leaf 22)) (Node (Leaf 23) (Leaf 24)))) (Node (Node (Node (Leaf 25) (Leaf 26)) (Node (Leaf 27) (Leaf 28))) (Node (Node (Leaf 29) (Leaf 30)) (Node (Leaf 31) (Leaf 32)))))) (Node (Node (Node (Node (Node (Leaf 33) (Leaf 34)) (Node (Leaf 35) (Leaf 36))) (Node (Node (Leaf 37) (Leaf 38)) (Node (Leaf 39) (Leaf 40)))) (Node (Node (Node (Leaf 41) (Leaf 42)) (Node (Leaf 43) (Leaf 44))) (Node (Node (Leaf 45) (Leaf 46)) (Node (Leaf 47) (Leaf 48))))) (Node (Node (Node (Node (Leaf 49) (Leaf 50)) (Node (Leaf 51) (Leaf 52))) (Node (Node (Leaf 53) (Leaf 54)) (Node (Leaf 55) (Leaf 56)))) (Node (Node (Node (Leaf 57) (Leaf 58)) (Node (Leaf 59) (Leaf 60))) (Node (Node (Leaf 61) (Leaf 62)) (Node (Leaf 63) (Leaf 64))))))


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
----------------- # função que funciona e traz o gabarito # -----------------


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






-------------------------------- # L / R # --------------------------------

--funçoes bemmmmmuteis e que separam esquerda direita; posições impar par;
--z8 = Node (Node (Node (Leaf 1) (Leaf 3)) (Node (Leaf 2) (Leaf 4))) (Node (Node (Leaf 5) (Leaf 7)) (Node (Leaf 6) (Leaf 8)))
-- entraf :: Tree                                                        -> Tree
-- -- inverte centro de uma arvore de 4 valores
-- entraf    (Node(Node (Leaf a)(Leaf b))(Node (Leaf c)(Leaf d)))        = Node (Node (Leaf a) (Leaf c)) (Node (Leaf b) (Leaf d))
-- --
-- entraf    (Node (Node a b)  (Node aa bb) )                           = centroinvertido (entraf a) (entraf b)
-- -- entraf    (Node a  b )                            = entraf  (centroinvertido a b)
-- -- entraf   a =a

-- centroinvertido :: Tree                                -> Tree                               -> Tree
-- centroinvertido    (Node (Leaf a) (Leaf b))            (Node (Leaf c) (Leaf d))               =  Node     (Node (Leaf a)    (Leaf b))        (Node  (Leaf c) (Leaf d))
-- centroinvertido    (Node (Node a b)  (Node aa bb) )    (Node (Node c d) (Node cc dd) )        =  Node     (Node (Node  a b) (Node  c d))     (Node  (Node  aa bb) (Node  cc dd))
-- centroinvertido    (Node a b)            (Node c d)               =  Node     (Node a b )        (Node  c d)
-- centroinvertido a b = Node a b


-------------------------- # resolução suprema # --------------------------
--trabalhando aqui agora. novo recomeço u.u

f :: Tree -> Tree
f    (Node a b) = Node (v a) (v b)
f    tree = tree

--v de vitoria
v :: Tree -> Tree
v tree = f (e tree)

e :: Tree -> Tree
e (Node (Node a b)  (Node aa bb) )     = invcentro (e (Node a b))  (e (Node aa bb))
e a = a

invcentro :: Tree -> Tree -> Tree
invcentro    (Node a b )    (Node c d )        =  Node     (Node a c)     (Node  b d)

--------------------- # resolução 7 linhas 2 funções # ---------------------

-- eic :: Tree                     -> Tree                    -> Tree
-- --caso esteja 
-- eic (Node (Leaf a) (Leaf b))    (Node (Leaf c) (Leaf d))   = Node (Node (Leaf a) (Leaf c)) (Node (Leaf b) (Leaf d))


-- e2 :: Tree -> Tree
-- e2 (Node (Node a b)  (Node aa bb) )     = invcentro (e (Node a b))  (e (Node aa bb))
-- e2 a = a
-- eic 
-- eic
-- m :: Tree           -> Tree
-- m  (Node a b)        = Node (m (e a) ) (m (e b))
-- m  tree              = tree



-- preciso fazer uma função que pos si mesma 
-- recebe uma arvore e  retorna ela mesma com posições impares remanejadas para serem as primeiras
-- e posições pares ficam em ultima posição. 



-- ip :: Tree                                                      -> Tree                                             -> Tree
-- ip    (Node a b)                                                   (Node c d)                                   = Node (Node a b) (Node c d)
-- ip    (Node (Node (Leaf a) (Leaf b)) (Node (Leaf c) (Leaf d)))     (Leaf 0)                                                     =  ip (Node (Leaf a) (Leaf c) )  (Node (Leaf b) (Leaf d) ) 
-- ip    (Node a b)                                                   tree                                                     =  Node (ip a tree) (ip b tree)


-- entrar entrar quando achar grupo de 4 leaf retornar grupo de 2 leaf - somente impares -
ip ::         Tree                                                         -> Tree            -> Tree

ip           (Node (Node (Leaf a) (Leaf b)) (Node (Leaf c) (Leaf d)))     (Leaf 0)           =    (Node (Leaf a) (Leaf c))
ip           (Node a b)                                                   (Leaf 0)           =    Node (ip  a (Leaf 0)) (ip  b (Leaf 0)) 
ip           (Leaf 0)     (Node (Node (Leaf a) (Leaf b)) (Node (Leaf c) (Leaf d)))           =    (Node (Leaf b) (Leaf d))
ip           (Leaf 0)                                                     (Node a b)         =    Node (ip  (Leaf 0) a) (ip  (Leaf 0) b) 
-- ip           a                                                             b                 =    Node (     (ip (Node a b) (Leaf 0))) (     (ip (Leaf 0) (Node a b) ))
-- ip          a   b = Node a b
-- ip           (Node (Node (Leaf a) (Leaf b)) (Node (Leaf c) (Leaf d)))     (Node x y)         =  ip    original  
-- ip           (Node a b)                                                   _                  =  Node (Node (ip  a (Leaf 0)) (ip  b (Leaf 0))) (Node (ip   (Leaf 0) a) (ip  (Leaf 0) b)) 




cip :: Tree                                                       -> Tree

cip    (Node (Node (Leaf a) (Leaf b)) (Node (Leaf c) (Leaf d)))    = (Node (Node (Leaf a) (Leaf c)) (Node (Leaf b) (Leaf d)))
cip    (Node (Node a b)  (Node aa bb) )                            = Node(cip (ip (Node (Node a b)  (Node aa bb) ) (Leaf 0))) (cip (ip (Leaf 0) (Node (Node a b)  (Node aa bb) ) ))
-- cip    a                                                           = a
-- cip    (Node a b)        = Node (     (ip (Node a b) (Leaf 0))) (     (ip (Leaf 0) (Node a b) ))
-- cip    (Node (Leaf a) (Leaf b))        = Node (ccip a ) (ccip b )
-- cip    (Node a b)                      = Node (cip a ) (cip b)

-- ccip :: Tree            -> Tree           -> Tree
-- ccip    


















------------------------------ # meme # ------------------------------

vv :: Tree -> Tree
vv tree = invcentro2 (invcentro2 tree (Leaf 1)) (Leaf 2)


invcentro2 :: Tree                                 -> Tree            -> Tree
invcentro2  (Node a b )                            (Node c d )        =  Node     (Node a c)     (Node  b d)
invcentro2  (Node (Node a b)  (Node aa bb) )       (Leaf 1)           = invcentro2 (invcentro2 (Node a b) (Leaf 1) )  (invcentro2 (Node aa bb) (Leaf 1) )
invcentro2  (Node a b)                             (Leaf 2)           = Node (vv a) (vv b)
invcentro2   a                                     _                  = a


------------------------------ # lixinhos # ------------------------------
