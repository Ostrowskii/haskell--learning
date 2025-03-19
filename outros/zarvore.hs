data Path = L Path | R Path | E deriving Show

data Tree = Node Tree Tree | Leaf Int deriving Show 


--arvore perfeita de 4 valores
caminho1 :: Path 
caminho1 = L (L E)

caminho2 :: Path 
caminho2 = L (R E)

caminho3 :: Path 
caminho3 = R (L E)

caminho4 :: Path 
caminho4 = R (R E)

--arvore perfeita de 8 caminhos
-- suposicao :: [Path]
-- suposicao = [caminhoo1, caminhoo2, caminhoo3, caminhoo4, caminhoo5, caminhoo6, caminhoo7, caminhoo8]



caminhoo1 :: Path 
caminhoo1 = L (L (L E))

caminhoo2 :: Path 
caminhoo2 = L (L (R E))

caminhoo3 :: Path 
caminhoo3 = L (R (L E))

caminhoo4 :: Path 
caminhoo4 = L (R (R E))

caminhoo5 :: Path 
caminhoo5 = R (L (L E))

caminhoo6 :: Path 
caminhoo6 = R (L (R E))

caminhoo7 :: Path 
caminhoo7 = R (R (L E))

caminhoo8 :: Path 
caminhoo8 = R (R (R E))
--fim zarvore

zarvore :: Tree
zarvore = Node(Node(Leaf 1) (Leaf 2)) (Node(Leaf 3) (Leaf 4))


zarvore2 :: Tree
zarvore2 = Node
                (Node
                     (Node(Leaf 1) (Leaf 2)) 
                     (Node(Leaf 3) (Leaf 4))
                )
                (Node
                    (Node(Leaf 5) (Leaf 6)) 
                    (Node(Leaf 7) (Leaf 8))
                )




ritree :: Tree -> [Tree]
ritree zarvore = rileaf (todoscaminhos zarvore) zarvore
   
rileaf :: [Path] -> Tree -> [Tree]
rileaf caminhos zarvore = map (\c -> walk (revertecaminho c E) zarvore) caminhos

walk :: Path -> Tree -> Tree
walk (L p) (Node a b) = walk p a
walk (R p) (Node a b) = walk p b
walk p     tree       = tree


treeToInt :: Tree -> [Int]
treeToInt (Leaf n) = [n]
treeToInt (Node a b) = treeToInt a ++ treeToInt b


suposicao :: [Path]
suposicao = [L (L (L E)), L (L (R E)), L (R (L E)), caminhoo4, caminhoo5, caminhoo6, caminhoo7, caminhoo8]



-- com certeza a função MAIS UTIL DE TODAS
todoscaminhos :: Tree -> [Path]
todoscaminhos (Leaf _) = [E]
todoscaminhos (Node left right) = map L (todoscaminhos left) ++ map R (todoscaminhos right)



-- criarcaminhos :: Tree          ->Tree            -> [Path]
-- -- criarcaminhos (Leaf n)                      = [criarcaminho ]
-- criarcaminhos (Node a b)                    = [criarcaminho]
-- criarcaminhos (Node a b)                    = [R] ++ (criarcaminho b)

--essa funcao vai trasnformar tree em todos paths possiveis
criarcaminho :: Tree               ->  Path                               -> Path
criarcaminho    (Node a b)             caminho                           = criarcaminho a (L caminho)
criarcaminho    (Leaf n)               caminho                           = caminho




--não será necessario provavelmente
revertecaminho :: Path         -> Path           -> Path
revertecaminho         E             a           = a
revertecaminho  (L restocaminho)     a           = revertecaminho restocaminho (L(a))
revertecaminho  (R restocaminho)     a           = revertecaminho restocaminho (R(a))

------------------------------
-- oque é criar um caminho dado uma arvore????
-- se eu quero [(L(E)), (R(E))] retirado de uma arvore de 2 valores... Node (Leaf 1) (Leaf 2)  como que eu faço???
--


-- data Path = L Path | R Path | E deriving Show

-- data Tree =   Node Tree Tree 
            -- | Leaf Int deriving Show 


-- função necessaria para chamar função com mais variaveis
-- inv :: Tree         ->     Tree
-- inv    zarvore      =      inverter zarvore Leaf 0 

-- recursao
-- uma função que acesse a posição 
-- inverter :: Tree    -> Tree          ->  Tree
-- inverter   Node a b    novaarvore    = 
-- inverter   Leaf x      novaarvore    =   

-- inverter  zarvore      erovraz   = 


--lixinho

caminho :: Path 
caminho = (L(R(L(R(E)))))
caminh2 :: Path 
caminh2 = (R(L(R(L(E)))))
caminh3 :: Path 
caminh3 = (L(L(L(R(R(R(R(R(L(R(L(R(L(R(L(E))))))))))))))))