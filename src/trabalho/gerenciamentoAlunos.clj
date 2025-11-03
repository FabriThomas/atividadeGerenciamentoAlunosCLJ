(ns trabalho.gerenciamentoAlunos
  (:gen-class))

(defn- lerDouble [prompt]
  (print prompt)
  (flush)
  (try
    (Double/parseDouble (read-line))
    (catch NumberFormatException _
      (println "\nEntrada inválida. Usando nota 0.0.")
      0.0)))

(defn- adicionarStatus [aluno]
  (let [status (if (>= (:nota aluno) 60) :aprovado :reprovado)]
    (assoc aluno :status status)))

(defn cadastrarAlunos [alunos]
  (println "\n--- Cadastrar Aluno ---")
  (print "Digite o nome do aluno: ")
  (flush)
  (let [nome (read-line)
        nota (lerDouble "Digite a nota (0 a 100): ")
        novoAluno {:nome nome :nota nota}]
    (println (str "Aluno '" nome "' cadastrado com nota " nota "."))
    (conj alunos novoAluno)))

(defn relatorioNotas [alunos]
  (println "\n--- Relatório de Notas ---")
  
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    
    (let [alunosComStatus (map adicionarStatus alunos)
          aprovados (filter #(= (:status %) :aprovado) alunosComStatus)
          notas (map :nota alunos)
          soma (reduce + notas)
          media (if (empty? notas) 0 (/ (double soma) (count notas)))]

      (println "\nRelatório Completo (Todos os Alunos):")
      (doseq [aluno alunosComStatus]
        (println aluno))

      (println "\nAlunos Aprovados:")
      (if (empty? aprovados)
        (println "Nenhum aluno aprovado.")
        (doseq [aluno aprovados]
          (println aluno)))

      (println "\n--- Média Geral ---")
      (println (format "Média de todas as notas: %.2f" media))))
  
  alunos)

(defn estatisticasGerais [alunos]
  (println "\n--- Estatísticas Gerais ---")
  
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    
    (let [totalAlunos (count alunos)
          alunosComStatus (map adicionarStatus alunos)
          numAprovados (count (filter #(= (:status %) :aprovado) alunosComStatus))
          numReprovados (count (filter #(= (:status %) :reprovado) alunosComStatus))
          notas (map :nota alunos)
          maiorNota (apply max notas)
          menorNota (apply min notas)
          soma (reduce + notas)
          media (if (empty? notas) 0 (/ (double soma) totalAlunos))]
          
      (println (str "Total de alunos cadastrados: " totalAlunos))
      (println (str "Número de aprovados: " numAprovados))
      (println (str "Número de reprovados: " numReprovados))
      (println (str "Maior nota: " maiorNota))
      (println (str "Menor nota: " menorNota))
      (println (format "Média geral da turma: %.2f" media))))
      
  alunos)
  
(defn mostrarMenu []
  (println "\n=== MENU PRINCIPAL ===")
  (println " 1 - Cadastrar Alunos")
  (println " 2 - Relatório de Notas")
  (println " 3 - Estatísticas Gerais")
  (println " 0 - Sair")
  (print "Escolha uma opção: ")
  (flush))

(defn obterEscolhaNumerica []
  (let [input (read-line)]
    (try
      (Integer/parseInt input)
      (catch NumberFormatException _
        -1))))

(defn -main
  [& args]
  (loop [listaAlunos []]
    (mostrarMenu)
    (let [choice (obterEscolhaNumerica)
          
          proximaLista (case choice
                         1 (cadastrarAlunos listaAlunos)
                         2 (relatorioNotas listaAlunos)
                         3 (estatisticasGerais listaAlunos)
                         0 listaAlunos
                         
                         (do
                           (println "\nOpção inválida. Tente novamente.")
                           listaAlunos))]
      
      (when (not= choice 0)
        (recur proximaLista)))))