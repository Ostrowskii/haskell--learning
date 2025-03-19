data Path = L Path | R Path | E deriving Show

data Tree = Node Tree Tree | Leaf Int deriving Show 


--variaveis de zarvores para não perder tempo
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


----------------- # funções de fato que vão resolver o problema # -----------------


--função para não ter que digitar tudo no terminal
ritree :: Tree -> [Tree]
ritree zarvore = rileaf (todoscaminhos zarvore) zarvore

--função que dado uma [path], ele retorna os valores para cada path da lista
rileaf :: [Path] -> Tree -> [Tree]
rileaf caminhos zarvore = map (\c -> walk (revertecaminho c E) zarvore) caminhos

--não será necessario provavelmente
revertecaminho :: Path         -> Path           -> Path
revertecaminho         E             a           = a
revertecaminho  (L restocaminho)     a           = revertecaminho restocaminho (L(a))
revertecaminho  (R restocaminho)     a           = revertecaminho restocaminho (R(a))

walk :: Path -> Tree -> Tree
walk (L p) (Node a b) = walk p a
walk (R p) (Node a b) = walk p b
walk p     tree       = tree

-- com certeza a função MAIS UTIL DE TODAS
-- essa funcao vai trasnformar tree em todos paths possiveis
todoscaminhos :: Tree -> [Path]
todoscaminhos (Leaf _) = [E]
todoscaminhos (Node left right) = map L (todoscaminhos left) ++ map R (todoscaminhos right)

-------------------------- # resolução suprema # --------------------------
-- vamos trocar [Path] por Tree pois vamos chamar uma função que retorna Tree e que usa [Path]
-- tc = todos os caminhos
tc :: Tree -> [Path]
tc (Leaf _) = [E]
tc (Node left right) = map L (tc left) ++ map R (tc right)





------------------------------ # lixinhos # ------------------------------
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

--lixinho q vou manter

treeToInt :: Tree -> [Int]
treeToInt (Leaf n) = [n]
treeToInt (Node a b) = treeToInt a ++ treeToInt b

caminho :: Path 
caminho = (L(R(L(R(E)))))
caminh2 :: Path 
caminh2 = (R(L(R(L(E)))))
caminh3 :: Path 
caminh3 = (L(L(L(R(R(R(R(R(L(R(L(R(L(R(L(E))))))))))))))))

--lixinho

