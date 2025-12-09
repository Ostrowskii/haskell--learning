data Path = L Path | R Path | E deriving Show

data Tree = Node Tree Tree | Leaf Int deriving Show


------------------------------ # resolução # ------------------------------
functionOne :: Tree -> Tree
functionOne tree = functionTwo (functionTwo tree (Leaf 1)) (Leaf 2)


functionTwo :: Tree                                 -> Tree            -> Tree
functionTwo  (Node a b )                            (Node c d )        =  Node     (Node a c)     (Node  b d)
functionTwo  (Node (Node a b)  (Node aa bb) )       (Leaf 1)           = functionTwo (functionTwo (Node a b) (Leaf 1) )  (functionTwo (Node aa bb) (Leaf 1) )
functionTwo  (Node a b)                             (Leaf 2)           = Node (functionOne a) (functionOne b)
functionTwo   a                                     _                  = a

--------------------------- # fim da resolução # ------------------------------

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
