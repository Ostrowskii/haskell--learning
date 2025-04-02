-- Let's serialize lists of uints as follows:
-- 
-- <Uint> ::= 0 | 1 <Uint>
-- <List> ::= 0 | 1 <Uint> <List>
-- 
-- For example, [1,2,3] serializes to '1 10 1 110 1 1110 0'.
-- 
-- Let f be a function that, given a number N, and a list of
-- numbers XS, sets the Nth number on XS to 0. For example:
-- - f(2, [0,1,2,3,4]) = [0,1,0,3,4]
-- - f(0, [7,7,7])     = [0,7,7]
-- - f(3, [4,3,2,1,0]) = [4,3,2,0,0]
-- 
-- Your goal is to implement f for Bits, in Haskell.
-- Do not use any type in your solution, other than Bits.
-- You can not convert Bits to Ints, or any other type.
-- Complete the code below, making the tests pass.

data Bits = O Bits | I Bits | E deriving (Show, Eq)


-------------------- # primeira versão # --------------------
fn :: Bits -> Bits -> Bits
fn    (I a)    b    =    exibeEpulanumero a b
fn    (O E)    b    =   (zeraEmostrarestante ( exibeEpulanumero E b))
fn     E       b    =   b
-- fn    (O E)

exibeEpulanumero :: Bits     -> Bits        -> Bits
exibeEpulanumero      a     (I b)           = I (exibeEpulanumero a b) 
-- exibeEpulanumero      a     (O b)           = O E
exibeEpulanumero      a     (O b)           = O (fn a b)

zeraEmostrarestante :: Bits                 -> Bits 
zeraEmostrarestante   (I b)  = zeraEmostrarestante b
zeraEmostrarestante   (O b)  = (I (O b))

----------------- # fim da primeira versão # -----------------
--------------------- # segunda versão # ---------------------




funcaodalucyzinha :: Bits          -> Bits        -> Bits
--                    POS           LISTA
-- caso seja para substituir o numero atual por 0 e mostrar o restante e assim... finalizando a função
-- o a representa que encontramos é a posição do numero que é para ser substituido por 0 e o valor de a (O E) significa que encontramos ele
funcaodalucyzinha    (O E)         (I b)          =  funcaodalucyzinha (O E) b
funcaodalucyzinha    (O E)         (O b)          =  I (O b)

-- precisamos de uma situação em que caso a posição não seja (O E), ele exiba a sequentia de "I" na lista e diminua "I" na posição quando encontrar "O" na lista
funcaodalucyzinha    (I a)         (O b)          = O (funcaodalucyzinha a b)
funcaodalucyzinha    (I a)         (I b)          = I (funcaodalucyzinha (I a) b)



-- a representa lista e b representa posição
-- funcaodalucyzinha     a            (I a) = 
-- funcaodalucyzinha     a            (O E)




------------------- # fim segunda versão # -------------------
------------------- # main com os testes # -------------------

main :: IO ()
main = do
  --                    10 = 1                            1            2                 3
  --                                                   s  n  t      s  n  n  t        s  n  n  n  t       não
  --                    n  t                           1  1  0      1  1  1  0        1  1  1  1  0        0
  let x0 = funcaodalucyzinha          (I (O E))                      (I (I (O     (I (I (I (O       (I (I (I (I (O       (O E)))))))))))))

  --                                                   s  n  t      s  t              s  n  n  n  t
  let y0 =                                             I (I (O     (I (O             (I (I (I (I (O       (O E))))))))))


  --                     110 = 2                       s  n  t      s  n  t          s  n  t       não
  --                    n  n  t                        1  1  0      1  1  0          1  1  0        0
  let x1 = funcaodalucyzinha          (I (I (O E)))                  (I (I (O     (I (I (O         (I (I (O       (O E))))))))))


  --                                                   s  n  t      s  n  t          s  t          não 
  let y1 =                                             I (I (O     (I (I (O         (I (O         (O E))))))))
  print $ x0 == y0 && x1 == y1

----------------- # fim main com os testes # -----------------
----------------------- # variaveis # -----------------------

v0 :: Bits 
v0  = (O E)


v1 :: Bits 
v1  = (I (O E)) 

v2 :: Bits 
v2  = (I (I (O     (I (I (I (O       (I (I (I (I (O       (O E)))))))))))))

v3 :: Bits 
v3  =  (I (I (O E))) 

v4 :: Bits 
v4  = (I (I (O     (I (I (O         (I (I (O       (O E))))))))))

v5 :: Bits 
v5  = (I (I ( I (I (O     (I (I (O         (I (I (O       (O E))))))))))))
--------------------- # fim variaveis # ---------------------