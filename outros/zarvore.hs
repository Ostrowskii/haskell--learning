data Path = L Path | R Path | E deriving Show

data Tree = Node Tree Tree | Leaf Int deriving Show 

caminho :: Path 
caminho = (L(R(L(R(E)))))
caminh2 :: Path 
caminh2 = (R(L(R(L(E)))))
caminh3 :: Path 
caminh3 = (L(L(L(R(R(R(R(R(L(R(L(R(L(R(L(E))))))))))))))))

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
                
-- 11:31
walk :: Path -> Tree -> Tree
walk (L p) (Node a b) = walk p a
walk (R p) (Node a b) = walk p b
walk p     tree       = tree

--ri = recebe informação e retorna... path? leaf? tree? 
-- ricaminho :: Path -> Tree -> Path
-- ricaminho   caminho  zarvore = revertecaminho caminho E

rileaf :: Path -> Tree -> Tree
rileaf   caminho  zarvore = walk (revertecaminho caminho (E)) zarvore

-- ritree :: Tree    -> [Tree]
-- ritree   zarvore = [(rileaf caminho1 zarvore), (rileaf caminho2 zarvore), (rileaf caminho3 zarvore), (rileaf caminho4 zarvore)]

-- ritree :: Tree -> [Int]
-- ritree zarvore = 
--     [ rileaf (todoscaminhos zarvore2 ) zarvore2
    -- , rileaf caminhoo2 zarvore2
    -- , rileaf caminhoo3 zarvore2
    -- , rileaf caminhoo4 zarvore2
    -- , rileaf caminhoo5 zarvore2
    -- , rileaf caminhoo6 zarvore2
    -- , rileaf caminhoo7 zarvore2
    -- , rileaf caminhoo8 zarvore2
    -- ]


-- data Path = L Path | R Path | E deriving Show

-- data Tree =   Node Tree Tree 
            -- | Leaf Int deriving Show 

todoscaminhos :: Tree -> [Int]
todoscaminhos (Leaf n) = [n]
todoscaminhos (Node a b) = todoscaminhos a ++ todoscaminhos b



revertecaminho :: Path         -> Path           -> Path
revertecaminho         E             a           = a
revertecaminho  (L restocaminho)     a           = revertecaminho restocaminho (L(a))
revertecaminho  (R restocaminho)     a           = revertecaminho restocaminho (R(a))




--lixinho

-- tc :: Tree -> Int
-- tc :: (Node a b)

-- rc :: Path -> Path -> Path
-- rc


-- todoscaminhos Node a b = todoscaminhos a todoscaminhos b
-- todoscaminhos Leaf numero = numero
