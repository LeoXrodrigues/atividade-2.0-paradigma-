(ns atividades.atividade)

(def alunos (atom [])) 

(defn cadastrarAluno []
  (println "Digite o nome do aluno:")
  (let [nome (read-line)]
    (if (empty? nome) nil
      (do
        (println "Insira a nota do aluno:")
        (let [nota (read-string (read-line))]
          (swap! alunos conj {:nome nome :nota nota}))))))

(defn calcularMedia []
  (let [total (reduce + (map :nota @alunos))
        quantidade (count @alunos)]
    (if (zero? quantidade) 0 
      (/ total quantidade))))

(defn relatorioNotas []
  (println "Relatorio de notas:")
  (doseq [aluno @alunos]
    (let [status (if (>= (:nota aluno) 6) "Aprovado" "Reprovado")]
      (println (str "Nome: " (:nome aluno) " Nota: " (:nota aluno) " Status: " status))))
  (println "Media geral da turma: " (calcularMedia)))

(defn estatisticasGerais []
  (let [total (count @alunos)
        aprovados (count (filter #(>= (:nota %) 6) @alunos))
        reprovados (- total aprovados)
        maiorNota (apply max (map :nota @alunos))
        menorNota (apply min (map :nota @alunos))]
    (println "Total de alunos: " total)
    (println "Aprovados: " aprovados)
    (println "Reprovados: " reprovados)
    (println "Maior nota: " maiorNota)
    (println "Menor nota: " menorNota)
    (println "Media geral da turma: " (calcularMedia))))

(defn buscarAluno []
  (println "Digite o nome do aluno para buscar:")
  (let [nome (read-line)
        aluno (first (filter #(= (:nome %) nome) @alunos))]
    (if aluno
      (let [status (if (>= (:nota aluno) 6) "Aprovado" "Reprovado")]
        (println (str "Nome: " (:nome aluno) " Nota: " (:nota aluno) " Status: " status)))
      (println "Aluno nao encontrado."))))

(defn exibirMenu []
    (println "=== MENU PRINCIPAL===")
    (println "1 - Cadastrar aluno")
    (println "2 - Relatorio de notas")
    (println "3 - Estatisticas gerais")
    (println "4 - Buscar aluno pelo nome")
    (println "0 - Sair")
)

(defn -main []
  (loop []
    (exibirMenu)
    (let [opcao (read-string (read-line))]
      (cond
        (= opcao 1) (do (cadastrarAluno) (recur))
        (= opcao 2) (do (relatorioNotas) (recur))
        (= opcao 3) (do (estatisticasGerais) (recur))
        (= opcao 4) (do (buscarAluno) (recur))))))