-- tipos livro
type Pessoa = String 
type Livro = String 
type BancodeDados = [(Pessoa, Livro)]

-- lista com tuplas
dados :: [(String, String)]
dados = [("Paulo","A MenteNova do Rei"), ("Ana","OSegredodeLuiza"), ("Paulo","OPequenoPrincipe"), ("Mauro","OCapital"), ("Francisco","OAutodaCompadecida")]

-- funções consulta livro

--  função que informa os livros que uma determinada pessoa tomou emprestado
-- livrosEmprestados dados "Paulo"
livrosEmprestados::BancodeDados-> Pessoa->[Livro]
livrosEmprestados [ ] _ = [ ]
livrosEmprestados ((inquilino, titulo): resto) fulano
    | inquilino == fulano = titulo : livrosEmprestados resto fulano
    | otherwise = livrosEmprestados resto fulano

-- tomaEmprestado dados "Carlos" "DomCasmurro"
-- novoBanco = tomaEmprestado dados "Carlos" "DomCasmurro"
-- livrosEmprestados novoBanco "Carlos"
tomaEmprestado :: BancodeDados -> Pessoa -> Livro -> BancodeDados
tomaEmprestado dBase pessoa titulo = (pessoa, titulo) : dBase

-- devolveLivro dados "Paulo" "OPequenoPrincipe"
-- devolveLivro dados "Carlos" "DomCasmurro"
devolveLivro :: BancodeDados -> Pessoa -> Livro -> BancodeDados
devolveLivro ((p, t): r) f l
    | p == f && t == l = r
    | otherwise = (p,t) : devolveLivro r f l
devolveLivro [ ] ful tit = error "Nao ha livro emprestado"

-- FUNCOES IMPLEMENTADAS