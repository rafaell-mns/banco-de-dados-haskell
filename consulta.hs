-- tipos livro
type Pessoa = String 
type Livro = String 
type BancodeDados = [(Pessoa, Livro)]

-- limite de emprestimos
limiteMaximo :: Int
limiteMaximo = 3

-- palavras-chave (outra estrutura anexada a Livro)
type PalavraChave = String
type Catalogo = [(Livro, [PalavraChave])]

-- lista com tuplas
dados :: [(String, String)]
dados = [("Paulo","A MenteNova do Rei"), 
        ("Ana","OSegredodeLuiza"), 
        ("Paulo","OPequenoPrincipe"), 
        ("Mauro","OCapital"), 
        ("Francisco","OAutodaCompadecida")]

-- palavras-chave pra cada livro
catalogo :: Catalogo
catalogo = [
    ("A MenteNova do Rei", ["ciencia", "fisica", "mente"]),
    ("OSegredodeLuiza", ["empreendedorismo", "negocios"]),
    ("OAutodaCompadecida", ["teatro", "comedia", "nordeste", "religiao"]),
    ("Biblia", ["religiao"])
    ]

-- funções consulta livro

--  função que informa os livros que uma determinada pessoa tomou emprestado
-- livrosEmprestados dados "Paulo"
livrosEmprestados::BancodeDados-> Pessoa->[Livro]
livrosEmprestados [ ] _ = [ ]
livrosEmprestados ((inquilino, titulo): resto) fulano
    | inquilino == fulano = titulo : livrosEmprestados resto fulano
    | otherwise = livrosEmprestados resto fulano

-- novoBanco = tomaEmprestado dados "Carlos" "DomCasmurro"
-- livrosEmprestados novoBanco "Carlos"
tomaEmprestado :: BancodeDados -> Pessoa -> Livro -> BancodeDados
tomaEmprestado dBase pessoa titulo
    | qtdLivros dBase pessoa >= limiteMaximo = error "Limite de livros atingido para esta pessoa!"
    | otherwise = (pessoa, titulo) : dBase

-- devolveLivro dados "Paulo" "OPequenoPrincipe"
-- devolveLivro dados "Carlos" "DomCasmurro"
devolveLivro :: BancodeDados -> Pessoa -> Livro -> BancodeDados
devolveLivro ((p, t): r) f l
    | p == f && t == l = r
    | otherwise = (p,t) : devolveLivro r f l
devolveLivro [ ] ful tit = error "Nao ha livro emprestado"

-- Uma função que informa todas as pessoas que tomaram emprestado um determinado livro.  
consultaLivro [ ] _ = [ ]
consultaLivro ((inquilino, titulo) : resto) livro
    | titulo == livro = inquilino : consultaLivro resto livro
    | otherwise = consultaLivro resto livro

estaEmprestado [] _ = False
estaEmprestado ((inquilino, titulo) : resto) livro
    | titulo == livro = True
    | otherwise = estaEmprestado resto livro

qtdLivros [] _ = 0
qtdLivros ((inquilino, titulo) : resto) pessoa
    | inquilino == pessoa = qtdLivros resto pessoa + 1
    | otherwise = qtdLivros resto pessoa

buscaPorPalavra [] _ = []
buscaPorPalavra ((titulo, palavras) : resto) palavraBuscada
    | elem palavraBuscada palavras = titulo : buscaPorPalavra resto palavraBuscada
    | otherwise = buscaPorPalavra resto palavraBuscada