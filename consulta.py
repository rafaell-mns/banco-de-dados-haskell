from datetime import date, timedelta
from typing import List, Tuple

Pessoa = str
Livro = str
DataEmprestimo = date
BancodeDados = List[Tuple[Pessoa, Livro, DataEmprestimo]]

PalavraChave = str
Catalogo = List[Tuple[Livro, List[PalavraChave]]]

LIMITE_MAXIMO = 3
PRAZO_DEVOLUCAO = timedelta(days=15)

dados_com_data: BancodeDados = [
    ("Paulo", "A MenteNova do Rei", date(2026, 4, 10)),
    ("Ana", "OSegredodeLuiza", date(2026, 5, 20))
]

catalogo: Catalogo = [
    ("A MenteNova do Rei", ["ciencia", "fisica", "mente"]),
    ("OSegredodeLuiza", ["empreendedorismo", "negocios"]),
    ("OAutodaCompadecida", ["teatro", "comedia", "nordeste", "religiao"]),
    ("Biblia", ["religiao"])
]

def livros_emprestados(db: BancodeDados, fulano: Pessoa) -> List[Livro]:
    return [titulo for inquilino, titulo, _ in db if inquilino == fulano]

def qtd_livros(db: BancodeDados, fulano: Pessoa) -> int:
    return len(livros_emprestados(db, fulano))

def toma_emprestado(db: BancodeDados, pessoa: Pessoa, titulo: Livro, data_emp: DataEmprestimo) -> BancodeDados:
    if qtd_livros(db, pessoa) >= LIMITE_MAXIMO:
        raise ValueError("Limite de livros atingido para esta pessoa!")
    return [(pessoa, titulo, data_emp)] + db

def devolve_livro(db: BancodeDados, fulano: Pessoa, titulo_livro: Livro) -> BancodeDados:
    if not db:
        raise ValueError("Nao ha livro emprestado")
    
    p, t, d = db[0]
    resto = db[1:]
    
    if p == fulano and t == titulo_livro:
        return resto
    else:
        return [(p, t, d)] + devolve_livro(resto, fulano, titulo_livro)

def consulta_livro(db: BancodeDados, livro_buscado: Livro) -> List[Pessoa]:
    return [inquilino for inquilino, titulo, _ in db if titulo == livro_buscado]

def esta_emprestado(db: BancodeDados, livro_buscado: Livro) -> bool:
    return any(titulo == livro_buscado for _, titulo, _ in db)

def busca_por_palavra(cat: Catalogo, palavra_buscada: PalavraChave) -> List[Livro]:
    return [titulo for titulo, palavras in cat if palavra_buscada in palavras]

def livros_vencidos(db: BancodeDados, data_hoje: date) -> List[Tuple[Pessoa, Livro]]:
    return [(pessoa, titulo) for pessoa, titulo, data_emp in db 
            if data_emp + PRAZO_DEVOLUCAO < data_hoje]

if __name__ == "__main__":    
    # Data simulada para os testes
    hoje = date(2026, 5, 24)
    print(f"Data de hoje: {hoje}\n")

    print("1. Livros com o Paulo:")
    print(livros_emprestados(dados_com_data, "Paulo"))
    
    print("\n2. Quantidade de livros com a Ana:")
    print(qtd_livros(dados_com_data, "Ana"))

    print("\n3. Verificando se 'OSegredodeLuiza' está emprestado:")
    print(esta_emprestado(dados_com_data, "OSegredodeLuiza"))

    print("\n4. Consultando quem pegou 'A MenteNova do Rei':")
    print(consulta_livro(dados_com_data, "A MenteNova do Rei"))

    print("\n5. Buscando livros com a palavra 'religiao':")
    print(busca_por_palavra(catalogo, "religiao"))

    print("\n6. Verificando livros vencidos (Prazo 15 dias):")
    print(livros_vencidos(dados_com_data, hoje))

    print("\n7. Testando novo empréstimo (Ana pegando novo livro):")
    novo_banco = toma_emprestado(dados_com_data, "Ana", "OAutodaCompadecida", hoje)
    print(novo_banco)

    print("\n8. Testando limite de empréstimos (Paulo tentando pegar mais livros):")
    banco_paulo = toma_emprestado(dados_com_data, "Paulo", "Livro 2", hoje)
    banco_paulo = toma_emprestado(banco_paulo, "Paulo", "Livro 3", hoje)
    try:
        # Aqui o Paulo já teria 3 livros (1 do dados_com_data + 2 novos), o próximo deve dar erro
        banco_paulo = toma_emprestado(banco_paulo, "Paulo", "Livro 4", hoje)
    except ValueError as e:
        print(f"ERRO ESPERADO: {e}")

    print("\n9. Testando devolução com sucesso (Paulo devolvendo 'A MenteNova do Rei'):")
    banco_pos_devolucao = devolve_livro(dados_com_data, "Paulo", "A MenteNova do Rei")
    print(banco_pos_devolucao)

    print("\n10. Testando devolução de livro inexistente:")
    try:
        devolve_livro(dados_com_data, "Ana", "Harry Potter")
    except ValueError as e:
        print(f"ERRO ESPERADO: {e}")