module Main where

import System.IO
import Text.Read (readMaybe)

-- Definição do tipo de dados para representar uma tarefa
data Tarefa = Tarefa 
    { descricao :: String 
    } deriving (Show, Eq)

-- Função para exibir uma tarefa de forma formatada
mostrarTarefa :: Int -> Tarefa -> String
mostrarTarefa indice (Tarefa desc) = show indice ++ ". " ++ desc

-- Função para exibir a lista de tarefas
exibirTarefas :: [Tarefa] -> IO ()
exibirTarefas [] = putStrLn "Nenhuma tarefa encontrada."
exibirTarefas tarefas = do
    putStrLn "\n=== LISTA DE TAREFAS ==="
    mapM_ putStrLn (zipWith mostrarTarefa [1..] tarefas)
    putStrLn ""

-- Função para adicionar uma nova tarefa
adicionarTarefa :: [Tarefa] -> IO [Tarefa]
adicionarTarefa tarefas = do
    putStr "Digite a descrição da tarefa: "
    hFlush stdout
    descricaoTarefa <- getLine
    if null (filter (/= ' ') descricaoTarefa)
        then do
            putStrLn "Erro: A descrição da tarefa não pode estar vazia!"
            return tarefas
        else do
            let novaTarefa = Tarefa descricaoTarefa
            putStrLn "Tarefa adicionada com sucesso!"
            return (tarefas ++ [novaTarefa])

-- Função para remover uma tarefa
removerTarefa :: [Tarefa] -> IO [Tarefa]
removerTarefa [] = do
    putStrLn "Não há tarefas para remover."
    return []
removerTarefa tarefas = do
    exibirTarefas tarefas
    putStr "Digite o número da tarefa a ser removida: "
    hFlush stdout
    entrada <- getLine
    case readMaybe entrada :: Maybe Int of
        Nothing -> do
            putStrLn "Erro: Por favor, digite um número válido."
            return tarefas
        Just indice -> 
            if indice < 1 || indice > length tarefas
                then do
                    putStrLn "Erro: Número da tarefa inválido."
                    return tarefas
                else do
                    let novasTarefas = removerElemento (indice - 1) tarefas
                    putStrLn "Tarefa removida com sucesso!"
                    return novasTarefas

-- Função auxiliar para remover um elemento por índice
removerElemento :: Int -> [a] -> [a]
removerElemento indice lista = take indice lista ++ drop (indice + 1) lista

-- Função para exibir o menu principal
exibirMenu :: IO ()
exibirMenu = do
    putStrLn "\n=== GERENCIADOR DE TAREFAS ==="
    putStrLn "1. Adicionar tarefa"
    putStrLn "2. Remover tarefa"
    putStrLn "3. Exibir tarefas"
    putStrLn "4. Sair"
    putStr "Escolha uma opção: "
    hFlush stdout

-- Função para obter a escolha do usuário
obterEscolha :: IO (Maybe Int)
obterEscolha = do
    entrada <- getLine
    return (readMaybe entrada)

-- Função principal do loop do programa
loopPrincipal :: [Tarefa] -> IO ()
loopPrincipal tarefas = do
    exibirMenu
    escolha <- obterEscolha
    case escolha of
        Just 1 -> do
            novasTarefas <- adicionarTarefa tarefas
            loopPrincipal novasTarefas
        Just 2 -> do
            novasTarefas <- removerTarefa tarefas
            loopPrincipal novasTarefas
        Just 3 -> do
            exibirTarefas tarefas
            loopPrincipal tarefas
        Just 4 -> do
            putStrLn "Obrigado por usar o Gerenciador de Tarefas!"
            return ()
        _ -> do
            putStrLn "Opção inválida! Por favor, escolha uma opção válida."
            loopPrincipal tarefas

-- Função principal
main :: IO ()
main = do
    putStrLn "Bem-vindo ao Gerenciador de Tarefas em Haskell!"
    putStrLn "Este programa permite gerenciar suas tarefas de forma simples."
    loopPrincipal []