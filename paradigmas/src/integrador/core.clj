(ns integrador.core)

(def nota-aprovacao 7.0)

(defn limpar-buffer []
  (flush))

(defn ler-nota []
  (loop []
    (print "Nota: ")
    (limpar-buffer)
    (let [entrada (read-line)
          nota (try
                 (Double/parseDouble entrada)
                 (catch Exception _ nil))]
      (cond
        (nil? nota)
        (do
          (println "Entrada invalida! Digite um número.")
          (recur))

        (or (< nota 0) (> nota 10))
        (do
          (println "Nota invalida! Digite um valor entre 0 e 10.")
          (recur))

        :else nota))))


(defn cadastrar-alunos []
  (println "\n-x- CADASTRO DE ALUNOS -x-")
  (println "Deixe o nome em branco para finalizar.")
  (loop [alunos []]
    (print "Nome do aluno: ")
    (limpar-buffer)
    (let [nome (read-line)]
      (if (or (nil? nome) (empty? (.trim nome)))
        (do
          (println (str "\nTotal de alunos cadastrados: " (count alunos)))
          alunos)
        (let [nota (ler-nota)
              novo-aluno {:nome (.trim nome) :nota nota}]
          (println (str "✓ Aluno " (:nome novo-aluno) " cadastrado com sucesso!"))
          (recur (conj alunos novo-aluno)))))))

(defn adicionar-status [aluno]
  (assoc aluno :status
         (if (>= (:nota aluno) nota-aprovacao)
           "Aprovado"
           "Reprovado")))

(defn calcular-media [alunos]
  (if (empty? alunos)
    0.0
    (/ (reduce + (map :nota alunos))
       (count alunos))))

(defn relatorio-notas [alunos]
  (println "\n-x- RELATÓRIO DE NOTAS -x-")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado ainda.")
    (let [alunos-com-status (map adicionar-status alunos)
          aprovados (filter #(= (:status %) "Aprovado") alunos-com-status)
          media (calcular-media alunos)]
      
      (println "\n-x- TODOS OS ALUNOS -x-")
      (doseq [aluno alunos-com-status]
        (println (format "Nome: %-20s | Nota: %.2f | Status: %s"
                        (:nome aluno)
                        (:nota aluno)
                        (:status aluno))))
      
      (println "\n-x- ALUNOS APROVADOS -x-")
      (if (empty? aprovados)
        (println "Nenhum aluno aprovado.")
        (doseq [aluno aprovados]
          (println (format "Nome: %-20s | Nota: %.2f"
                          (:nome aluno)
                          (:nota aluno)))))
      
      (println (format "\nMédia geral da turma: %.2f" media)))))

(defn estatisticas-gerais [alunos]
  (println "\n ESTATISTICAS GERAIS ")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado ainda.")
    (let [alunos-com-status (map adicionar-status alunos)
          total (count alunos)
          aprovados (filter #(= (:status %) "Aprovado") alunos-com-status)
          reprovados (filter #(= (:status %) "Reprovado") alunos-com-status)
          notas (map :nota alunos)
          maior-nota (apply max notas)
          menor-nota (apply min notas)
          media (calcular-media alunos)]
      
      (println (format "Total de alunos cadastrados: %d" total))
      (println (format "Alunos aprovados: %d (%.1f%%)"
                      (count aprovados)
                      (* 100.0 (/ (count aprovados) total))))
      (println (format "Alunos reprovados: %d (%.1f%%)"
                      (count reprovados)
                      (* 100.0 (/ (count reprovados) total))))
      (println (format "Maior nota: %.2f" maior-nota))
      (println (format "Menor nota: %.2f" menor-nota))
      (println (format "Média geral da turma: %.2f" media)))))

(defn buscar-aluno [alunos]
  (println "\n-x- BUSCAR ALUNO -x-")
  (if (empty? alunos)
    (println "Nenhum aluno cadastrado ainda.")
    (do
      (print "Digite o nome do aluno: ")
      (limpar-buffer)
      (let [nome-busca (.trim (read-line))
            alunos-com-status (map adicionar-status alunos)
            resultado (filter #(= (.toLowerCase (:nome %))
                                 (.toLowerCase nome-busca))
                            alunos-com-status)]
        (if (empty? resultado)
          (println (format "Aluno '%s' nao encontrado." nome-busca))
          (doseq [aluno resultado]
            (println (format "\nNome: %s" (:nome aluno)))
            (println (format "Nota: %.2f" (:nota aluno)))
            (println (format "Status: %s" (:status aluno)))))))))

(defn exibir-menu []
  (println "\n-x- MENU PRINCIPAL -x-")
  (println "1 - Cadastrar Alunos")
  (println "2 - Relatorio de Notas")
  (println "3 - Estatisticas Gerais")
  (println "4 - Buscar aluno pelo nome")
  (println "0 - Sair")
  (print "Escolha uma opcao: ")
  (limpar-buffer))

(defn ler-opcao []
  (try
    (Integer/parseInt (read-line))
    (catch Exception _
      -1)))

(defn executar-menu [alunos]
  (loop [alunos-atuais alunos]
    (exibir-menu)
    (let [opcao (ler-opcao)]
      (cond
        (= opcao 0)
        (println "\nEncerrando o sistema")
        
        (= opcao 1)
        (recur (cadastrar-alunos))
        
        (= opcao 2)
        (do
          (relatorio-notas alunos-atuais)
          (recur alunos-atuais))
        
        (= opcao 3)
        (do
          (estatisticas-gerais alunos-atuais)
          (recur alunos-atuais))
        
        (= opcao 4)
        (do
          (buscar-aluno alunos-atuais)
          (recur alunos-atuais))
        
        :else
        (do
          (println "\nOpcao invalida! Tente novamente")
          (recur alunos-atuais))))))

(defn -main [& args]
  (println "=================================")
  (println "SISTEMA DE GERENCIAMENTO DE ALUNOS")
  (println "=================================")
  (executar-menu []))

(comment
  (-main))