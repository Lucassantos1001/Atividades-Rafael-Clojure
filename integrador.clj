(ns atividades.integrador
  (:require [clojure.string :as str]))

(def alunos (atom []))

(defn ler-entrada [prompt]
  (print prompt)
  (flush)
  (read-line))

(defn cadastrar-alunos []
  (println "\n=== CADASTRO DE ALUNOS ===")
  (loop []
    (let [nome (ler-entrada "Nome do aluno (deixe em branco para sair): ")
          nome-trim (str/trim nome)]
      (if (empty? nome-trim)
        (println "Cadastro finalizado.\n")
        (do
          (let [nota-str (ler-entrada (str "Nota de " nome-trim ": "))
                nota (try
                       (Double/parseDouble nota-str)
                       (catch Exception _
                         (println "Nota invalida! Insira um numero.")
                         nil))]
            (when nota
              (swap! alunos conj {:nome nome-trim :nota nota})))
          (recur))))))

(defn calcular-status [nota]
  (if (>= nota 6.0) "Aprovado" "Reprovado"))

(defn relatorio-notas []
  (println "\n=== RELATORIO DE NOTAS ===")
  (if (empty? @alunos)
    (println "Nenhum aluno cadastrado.\n")
    (do
      (doseq [a @alunos]
        (println (:nome a) "- Nota:" (:nota a) "- Status:" (calcular-status (:nota a))))
      (let [notas (map :nota @alunos)
            media (/ (reduce + notas) (count notas))
            aprovados (filter #(>= (:nota %) 6.0) @alunos)]
        (println "\nAlunos aprovados:")
        (doseq [a aprovados]
          (println (:nome a)))
        (println (format "\nMedia geral da turma: %.2f\n" media))))))

(defn estatisticas-gerais []
  (println "\n=== ESTATISTICAS GERAIS ===")
  (if (empty? @alunos)
    (println "Nenhum aluno cadastrado.\n")
    (let [notas (map :nota @alunos)
          total (count @alunos)
          aprovados (count (filter #(>= (:nota %) 6.0) @alunos))
          reprovados (- total aprovados)
          maior (apply max notas)
          menor (apply min notas)
          media (/ (reduce + notas) total)]
      (println "Total de alunos:" total)
      (println "Aprovados:" aprovados)
      (println "Reprovados:" reprovados)
      (println "Maior nota:" maior)
      (println "Menor nota:" menor)
      (println (format "Media geral: %.2f\n" media)))))

(defn buscar-aluno []
  (println "\n=== BUSCAR ALUNO ===")
  (let [nome (ler-entrada "Digite o nome do aluno: ")
        nome-trim (str/trim nome)
        encontrado (first (filter #(= (str/lower-case (:nome %))
                                      (str/lower-case nome-trim))
                                  @alunos))]
    (if encontrado
      (println (:nome encontrado) "- Nota:" (:nota encontrado) "- Status:" (calcular-status (:nota encontrado)) "\n")
      (println "Aluno nao encontrado.\n"))))

(defn exibir-menu []
  (println "=== MENU PRINCIPAL ===")
  (println "1 - Cadastrar Alunos")
  (println "2 - Relatorio de Notas")
  (println "3 - Estatisticas Gerais")
  (println "4 - Buscar Aluno")
  (println "0 - Sair"))

(defn -main []
  (loop []
    (exibir-menu)
    (let [opcao (ler-entrada "Escolha uma opcao: ")
          opcao-trim (str/trim opcao)]
      (case opcao-trim
        "1" (do (cadastrar-alunos) (recur))
        "2" (do (relatorio-notas) (recur))
        "3" (do (estatisticas-gerais) (recur))
        "4" (do (buscar-aluno) (recur))
        "0" (println "\nSaindo do sistema. Até logo!")
        (do
          (println "Opção inválida.\n")
          (recur))))))

