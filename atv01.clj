(ns atividadeAvaliativa.atv01)

(defn ler-nota []
  (try
    (Double/parseDouble (read-line))
    (catch Exception e
      (println "Nota inválida! Usando 0.0")
      0.0)))

(defn cadastrar-alunos [alunos]
  (println "\n=== | CADASTRAR ALUNOS | ===")
  (println "Deixe o nome em branco para finalizar o cadastro")
  (loop [lista-alunos alunos]
    (print "Nome do aluno: ")
    (flush)
    (let [nome (read-line)]
      (if (or (nil? nome) (empty? nome))
        (do
          (println "Cadastro finalizado!")
          lista-alunos)
        (do
          (print "Nota do aluno: ")
          (flush)
          (let [nota (ler-nota)
                novo-aluno {:nome nome :nota nota}]
            (println (str "Aluno " nome " cadastrado com sucesso!"))
            (recur (conj lista-alunos novo-aluno))))))))

(defn adicionar-status [aluno]
  (let [nota (:nota aluno)
        status (if (>= nota 6.0) "Aprovado" "Reprovado")]
    (assoc aluno :status status)
  )
)

(defn calcular-media [alunos]
  (if (empty? alunos)
    0.0
    (let [soma (reduce + (map :nota alunos))
          total (count alunos)]
      (/ soma total))))

(defn relatorio-notas [alunos]
  (println "\n=== | RELATÓRIO DE NOTAS | ===")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    (let [alunos-com-status (map adicionar-status alunos)
          aprovados (filter #(= (:status %) "Aprovado.") alunos-com-status)
          media (calcular-media alunos)]
      
      (println "\nTodos os alunos:")
      (doseq [aluno alunos-com-status]
        (println (str "Nome: " (:nome aluno) 
                      " | Nota: " (:nota aluno) 
                      " | Status: " (:status aluno))))
      
      (println "\n=== | Alunos Aprovados | ===")
      (if (empty? aprovados)
        (println "Nenhum aluno aprovado.")
        (doseq [aluno aprovados]
          (println (str "Nome: " (:nome aluno) " | Nota: " (:nota aluno)))))
      
      (println (str "\nMédia geral da turma: " (format "%.2f" media))))))

(defn estatisticas-gerais [alunos]
  (println "\n=== | ESTATÍSTICAS GERAIS | ===")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado!")
    (let [alunos-com-status (map adicionar-status alunos)
          total (count alunos)
          aprovados (count (filter #(= (:status %) "Aprovado") alunos-com-status))
          reprovados (count (filter #(= (:status %) "Reprovado") alunos-com-status))
          notas (map :nota alunos)
          maior-nota (apply max notas)
          menor-nota (apply min notas)
          media (calcular-media alunos)]
      
      (println (str "Total de alunos: " total))
      (println (str "Aprovados: " aprovados))
      (println (str "Reprovados: " reprovados))
      (println (str "Maior nota: " maior-nota))
      (println (str "Menor nota: " menor-nota))
      (println (str "Média geral: " (format "%.2f" media))))))

(defn exibir-menu []
  (println "\n=== | MENU PRINCIPAL | ===")
  (println "1 - Cadastrar Alunos")
  (println "2 - Relatório de Notas")
  (println "3 - Estatísticas Gerais")
  (println "0 - Sair")
  (print "Escolha uma opção: ")
  (flush))

(defn -main []
  (println "Sistema de Gerenciamento de Alunos")
  (loop [alunos []]
    (exibir-menu)
    (let [opcao (read-line)]
      (cond
        (= opcao "1") (recur (cadastrar-alunos alunos))
        (= opcao "2") (do (relatorio-notas alunos) (recur alunos))
        (= opcao "3") (do (estatisticas-gerais alunos) (recur alunos))
        (= opcao "0") (println "\nEncerrando...")
        :else (do (println "Opção inválida! Tente novamente.") (recur alunos))))))

