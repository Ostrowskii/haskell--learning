area :: Float -> Float
area    raio = pi*raio*raio

perimetro :: Float -> Float
perimetro    raio   = 2* pi * raio

hipotenusa :: Float -> Float -> Float
hipotenusa    a        b     = sqrt (a*a +b*b)

diferencaAreaCirculo :: Float -> Float -> Float
diferencaAreaCirculo    a        b     = abs (area a - area b)


-- funções fornecidas pelo haskell
-- abs         retorna valor absoluto |a|

-- truncate    retorna o inteiro sem a parte fracionário do número
-- ceiling     retorna o argumento arredondado para cima
-- floor       retorna o argumento arredondado para baixo
-- round       retorna o argumento arredondado para o mais proximo

-- cos         retorna o cosseno de um número descrito em radianos
-- sin         retorna o seno de um número descrito em radianos
-- tan         retorna a tangente de um número descrito em radianos


-- div         retorna o quociente inteiro da divisão 
--  de dois inteiros (não considera o resto)
-- mod         retorna só o resto da divisão

-- exp         retorna e^n
-- sqrt        retorna raiz quadrada do argumento

-- lcm         retorna mmc de dois numeros minimo mult comum
-- pi


-- operadores relacionais
-- >
-- >=
-- <
-- <=
-- ==
-- /=  a diferente b

-- operadores aritiméticos
-- +
-- -
-- *
-- /
-- ^
-- div a b 
-- mod a b

--SEGUNDA AULA https://www.youtube.com/watch?v=0wU0dOQQfLs

--condicionais if-then-else

maior :: Int -> Int -> Int
maior    a    b      = if a >= b then a  else b

