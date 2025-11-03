(ns integrador.app
  (:gen-class)
  (:require [clojure.string :as str]))

;; =========================================================
;; Utilidades
;; =========================================================

(defn nota-para-status
  [nota]
  (if (>= nota 6.0)
    "Aprovado"
    "Reprovado"))

(defn ler-numero
  "Lê uma linha e converte para double. (sem validação chata)"
  []
  (Double/parseDouble (read-line)))

(defn anexar-status
  "Recebe um aluno {:nome .. :nota ..} e devolve com :status."
  [aluno]
  (assoc aluno :status (nota-para-status (:nota aluno))))

(defn media-turma
  [alunos]
  (if (empty? alunos)
    0.0
    (let [soma (reduce + (map :nota alunos))]
      (/ soma (count alunos)))))

;; =========================================================
;; 1) Cadastro
;; =========================================================

(defn coletar-alunos
  "Permite digitar vários alunos até nome vazio.
   Retorna o vetor anterior + os novos."
  [alunos]
  (println "------------------------------")
  (println "CADASTRO DE ALUNOS")
  (println "Deixe o nome em branco para encerrar.")
  (loop [acum alunos]
    (print "Nome: ")
    (flush)
    (let [nome (read-line)]
      (if (str/blank? nome)
        (do
          (println "Fim do cadastro.")
          acum)
        (do
          (print "Nota: ")
          (flush)
          (let [nota (ler-numero)
                novo {:nome nome :nota nota}]
            (println ">> Aluno registrado.")
            (recur (conj acum novo))))))))

;; =========================================================
;; 2) Relatório de Notas
;; =========================================================

(defn mostrar-relatorio
  [alunos]
  (println "------------------------------")
  (println "RELATÓRIO DE NOTAS")
  (if (empty? alunos)
    (println "Nenhum aluno disponível.")
    (let [alunos-status (mapv anexar-status alunos)
          aprovados     (filter #(= "Aprovado" (:status %)) alunos-status)
          media         (media-turma alunos)]
      (println "\nTodos os alunos:")
      (doseq [{:keys [nome nota]} alunos-status]
        (println (str "- " nome " (" nota ")")))
      (println "\nApenas aprovados:")
      (if (seq aprovados)
        (doseq [{:keys [nome nota]} aprovados]
          (println (str "✓ " nome " - " nota)))
        (println "Nenhum aprovado no momento."))
      (println (format "\nMédia geral: %.2f" media))))
  alunos)

;; =========================================================
;; 3) Estatísticas Gerais
;; =========================================================

(defn painel-estatisticas
  [alunos]
  (println "------------------------------")
  (println "ESTATÍSTICAS GERAIS")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado.")
    (let [com-status  (map anexar-status alunos)
          total       (count com-status)
          aprovados   (count (filter #(= "Aprovado" (:status %)) com-status))
          reprovados  (- total aprovados)
          notas       (map :nota com-status)
          maior-nota  (apply max notas)
          menor-nota  (apply min notas)
          media       (media-turma com-status)]
      (println "Total de alunos:" total)
      (println "Aprovados:" aprovados)
      (println "Reprovados:" reprovados)
      (println "Maior nota:" maior-nota)
      (println "Menor nota:" menor-nota)
      (println (format "Média da turma: %.2f" media))))
  alunos)

;; =========================================================
;; 4) Buscar aluno (desafio)
;; =========================================================

(defn procurar-por-nome
  [alunos]
  (println "------------------------------")
  (println "BUSCAR ALUNO")
  (if (empty? alunos)
    (println "Sem alunos no sistema.")
    (do
      (print "Digite o nome: ")
      (flush)
      (let [busca (read-line)
            normaliza (fn [s] (str/lower-case (str/trim s)))
            resultado (->> alunos
                           (map anexar-status)
                           (filter #(= (normaliza busca)
                                       (normaliza (:nome %)))))]
        (if (seq resultado)
          (doseq [{:keys [nome nota status]} resultado]
            (println "------------------")
            (println "Nome:  " nome)
            (println "Nota:  " nota)
            (println "Status:" status))
          (println "Nenhum aluno encontrado com esse nome.")))))
  alunos)

;; =========================================================
;; Menu
;; =========================================================

(defn exibir-menu []
  (println)
  (println "=== MENU PRINCIPAL ===")
  (println "1 - Cadastrar alunos")
  (println "2 - Relatório de notas")
  (println "3 - Estatísticas gerais")
  (println "4 - Buscar aluno pelo nome")
  (println "0 - Sair")
  (print "Escolha uma opção: ")
  (flush))

(defn -main
  [& _]
  (loop [alunos []]
    (exibir-menu)
    (let [op (read-line)]
      (case op
        "1" (recur (coletar-alunos alunos))
        "2" (recur (mostrar-relatorio alunos))
        "3" (recur (painel-estatisticas alunos))
        "4" (recur (procurar-por-nome alunos))
        "0" (println "Encerrando o programa...")
        (do
          (println "Opção inválida.")
          (recur alunos))))))
