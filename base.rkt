#lang racket
(require "Ordenacao.rkt")
;;funcao que recebe a string contendo as palavras a serem contadas e retorna
;;a string a ser escrita no arquivo de saida, onde essa string eh formada
;;por n linhas, onde cada linha contem uma palavra e sua contagem de aparicao na
;;string de entrada.
;; string inteiro -> string
(define (conta-palavras text n)
 (formatarArquivo 
                 (merge-sort(
                             ctloga-palavra (string-split text) '()))n))


;;Parser de argumentos da linha de comando
(define output-function (make-parameter "output.txt"))
(define number-of-words (make-parameter "5"))
(define input-function (make-parameter "texto.txt"))

(define args (command-line #:program "contador-palavras"
                           #:once-each
                           [("-i" "--input") if
                             "nome do arquivo de entrada (default: texto.txt)"
                             (input-function if)]
                           [("-o" "--output") of
                             "nome do arquivo de saida (default: output.txt)"
                             (output-function of)]
                           [("-n") n
                             "numero de palavras (default: 5)"
                             (number-of-words n)]
                           #:args ()
                           (list (input-function) (output-function) (number-of-words))))

(define arg-lst args)

(define input-file (first arg-lst))  
(define output-file (second arg-lst))
(define number-words (third arg-lst))

;;leitura do arquivo de entrada
(define in-port (open-input-file input-file))
(define input-text (port->string in-port))
(close-input-port in-port)

;;criacao do texto de saida
;;Essa criacao eh feita pela chamada da funcao conta palavras
(define output-text (conta-palavras input-text (string->number number-words)))
;;escrita do resultado no arquivo de saida.
(define out-port (open-output-file output-file #:exists 'replace))
(display output-text out-port)
(close-output-port out-port)

