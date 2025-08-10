;;  Автор: Я.Колбасин  yarko.29112@gmail.com 
;;
;;  Запуск: 
;;
;;  (sysChdir (strCat (sysHome) (strChr 92) "SQL"))
;;  (sqlStart)
;;

(defun sqlDrop (TABLENAME) 
  (TRY 
       (SYSERASE (STRCAT (A2S TABLENAME) ".dat")) 
   EXCEPT 
       (PRINTSLINE (STRCAT "Таблица " (A2S TABLENAME) " не существует.")))
       (QUOTE SQL_OK))
;;
(defun len (X &OPTIONAL (L 0)) 
   (ITER (FOR I IN X) (SUMMING 1 INTO L))) 
;;
(defun sqlCreate (TABLENAME TYPES) 
   (IF (STRINGP TABLENAME) 
       (IF (NOT (FILEXISTP (STRCAT TABLENAME ".dat")))
           (PROGN 
                  (LET ((TT (GENSYM (QUOTE T)))
                        (FLAG T) 
                        (L NIL))
                      (FILOPEN TT (STRCAT TABLENAME ".dat") 1) 
                      (ITER (FOR NAME-TYPE IN TYPES) 
                            (IF (ATOM NAME-TYPE) 
                                (SETQ FLAG NIL) 
                                (IF (NOT (= (LEN NAME-TYPE) 2))
                                    (SETQ FLAG NIL) 
                                    (IF (OR (EQ (NTH 1 NAME-TYPE) (QUOTE NUM))
                                            (EQ (NTH 1 NAME-TYPE) (QUOTE STR)))
                                       (COLLECTING NAME-TYPE INTO L)
                                       (SETQ FLAG NIL)))))
                      (IF (EQ FLAG (QUOTE NIL)) 
                          (PRINTSLINE (STRCAT "Неверно указан один из параметров  'Create  table " TABLENAME " " 
                                      (OUTPUT TYPES) "'."))
                          (FILPUTLINE TT L))
                          (FILCLOSE TT)))
           (PRINTSLINE (STRCAT "Таблица " TABLENAME " уже " "существует.")))
       (IF (NOT (FILEXISTP (STRCAT (OUTPUT TABLENAME) ".dat")))
           (PROGN 
                (LET ((TT (GENSYM (QUOTE T))) 
                      (FLAG T)
                      (L NIL))
                  (FILOPEN TT (STRCAT (OUTPUT TABLENAME) ".dat") 1) 
                  (ITER (FOR NAME-TYPE IN TYPES)
                        (IF (ATOM NAME-TYPE) 
                            (SETQ FLAG NIL) 
                            (IF (NOT (= (LEN NAME-TYPE) 2))
                                (SETQ FLAG NIL) 
                                (IF (OR (EQ (NTH 1 NAME-TYPE) (QUOTE NUM))
                                        (EQ (NTH 1 NAME-TYPE) (QUOTE STR)))
                                   (COLLECTING NAME-TYPE INTO L) 
                                   (SETQ FLAG NIL)))))
                  (IF (EQ FLAG (QUOTE NIL))
                      (PRINTSLINE (STRCAT "Неверно указан один из параметров 'Create table " (OUTPUT TABLENAME)
                                   " " (OUTPUT TYPES) "'."))
                      (FILPUTLINE TT L))
                  (FILCLOSE TT)))
       (PRINTSLINE (STRCAT "Таблица " (OUTPUT TABLENAME) " уже существует."))))
       (QUOTE SQL_OK)) 
;;
(defun Drop (TABLENAME) 
   (IF (STRINGP TABLENAME) 
       (TRY 
            (PROGN 
                   (SYSERASE (STRCAT TABLENAME ".dat")) 
                   (LET ((T (GENSYM (QUOTE T))))
                         (FILOPEN T (STRCAT TABLENAME ".dat") 1)
                         (FILCLOSE T)))
       EXCEPT 
            (TRY 
                  (SYSERASE TABLENAME) 
             EXCEPT 
                  (PROGN 
                         (PRINTSLINE (STRCAT "Таблица " TABLENAME " не существует."))
                         (QUOTE SQL_OK))))
       (TRY 
            (PROGN 
                   (SYSERASE (STRCAT (OUTPUT TABLENAME) ".dat"))
                   (LET ((T (GENSYM (QUOTE T)))) 
                        (FILOPEN T (STRCAT (OUTPUT TABLENAME) ".dat") 1)
                        (FILCLOSE T)))
        EXCEPT 
            (PROGN 
                   (PRINTSLINE (STRCAT "Таблица " (OUTPUT TABLENAME) " существует."))
                   (QUOTE SQL_OK)))))
;;
(defun colecting (ELEM L) 
   (ITER (FOR I FROM 0 TO 1) 
         (COLLECTING ELEM INTO L) (RETURN L)))
;;
(defun sqlInsert (TABLENAME VALUES) 
 (IF (STRINGP TABLENAME) 
     (PROGN 
          (LET ((RES "") 
                (T1 (GENSYM (QUOTE T1))))
             (FILOPEN T1 (STRCAT TABLENAME ".dat") -1)
             (LET ((LINE (INPUT (FILGETLINE T1 0))))
                   (PROGN 
                      (ITER (FOR I FROM 0 TO (- (LEN VALUES) 1))
                            (IF (TRUETYPE LINE VALUES I)
                                (PROGN 
                                       (SETQ RES (STRCAT RES (OUTPUT (NTH I VALUES)))) 
                                       (SETQ RES (STRCAT RES "|")))
                                (PROGN (SETQ RES "") 
                                       (RETURN (PRINTSLINE (STRCAT "Неверный" " тип" " данных."))))))
                      (FILCLOSE T1)))
             (LET ((T1 (GENSYM (QUOTE T1))))
                   (TRY 
                       (PROGN 
                            (COND ((NOT (NULL RES)) 
                                   (FILOPEN T1 (STRCAT (OUTPUT TABLENAME) ".dat") 2)
                                   (FILPUTLINE T1 (OUTPUT RES))
                                   (FILCLOSE T1))))
                    EXCEPT 
                            (PRINTSLINE (STRCAT "Таблица " (OUTPUT TABLENAME) " не" " существует."))))
            (QUOTE SQL_OK)))
     (PROGN 
          (LET ((RES "") 
                (T1 (GENSYM (QUOTE T1))))
            (FILOPEN T1 (STRCAT TABLENAME ".dat") -1)
            (LET ((LINE (INPUT (FILGETLINE T1 0))))
                  (PROGN 
                        (ITER (FOR I FROM 0 TO (- (LEN VALUES) 1))
                              (IF (TRUETYPE LINE VALUES I)
                                  (PROGN 
                                        (SETQ RES (STRCAT RES (OUTPUT (NTH I VALUES))))
                                        (SETQ RES (STRCAT RES "|")))
                                  (PROGN 
                                        (SETQ RES "") 
                                        (RETURN (PRINTSLINE (STRCAT "Неверный" " тип" " данных."))))))
                        (FILCLOSE T1)))
            (LET ((T1 (GENSYM (QUOTE T1))))
                 (TRY 
                      (PROGN 
                             (COND ((NOT (NULL RES)) 
                                 (FILOPEN T1 (STRCAT (OUTPUT TABLENAME) ".dat") 2) 
                                 (FILPUTLINE T1 (OUTPUT RES))
                                 (FILCLOSE T1))))
                 EXCEPT 
                      (PRINTSLINE (STRCAT "Таблица " (OUTPUT TABLENAME) " не" " существует."))))
            (QUOTE SQL_OK)))))
;;
(defun trueType (TYPES INP N) 
   (IF (EQ (CADR (NTH N TYPES)) (QUOTE NUM))
       (IF (NUMBERP (NTH N INP)) T NIL)
       (IF (NOT (EQ (CADR (NTH N TYPES)) (QUOTE STR)))
           NIL (IF (NOT (NUMBERP (NTH N INP))) T NIL))))
;;
(defun like (STR SUBSTR) 
   (IF (= (LEN (EXPLODE SUBSTR)) 3)
       (IF (MEMBER (CADR (EXPLODE SUBSTR)) (EXPLODE STR)) T NIL)
       (PRINTSLINE "Я реализовал только для одного символа :( После ЛШЮП постараюсь реализовать полный like")))
;;
(defun A2s (ATOM) (OUTPUT ATOM))
;;
(defun split (S) 
   (LET ((STR (CDR (EXPLODE S)))
         (RES NIL) 
         (WORD ""))
     (ITER (FOR I IN STR) 
         (IF (EQ I (QUOTE &LPAR)) 
             (SETQ WORD (STRCAT WORD "("))
             (IF (EQ I (QUOTE &RPAR)) 
                 (SETQ WORD (STRCAT WORD ")"))
                 (IF (EQ I (QUOTE &DT)) 
                     (SETQ WORD (STRCAT WORD "."))
                     (IF (EQ I (QUOTE &DQ))
                         (COLLECTING WORD INTO RES) 
                         (IF (EQ I (QUOTE &BL))
                             (PROGN 
                                 (COLLECTING WORD INTO RES) 
                                 (SETQ WORD ""))
                             (SETQ WORD (STRCAT WORD (OUTPUT I))))))))) RES))
;;
(defun fields (COMAND) 
   (LET ((FIELDS (CADDDR COMAND)))
      (ITER (FOR I IN (CDDDDR COMAND))
         (SETQ FIELDS (STRCAT FIELDS " ")) 
         (SETQ FIELDS (STRCAT FIELDS I)))
      (INPUT FIELDS)))
;;
(defun sqlValues (COMAND) 
    (LET ((FIELDS (NTH 4 COMAND))) 
       (ITER (FOR I IN (CDR (CDDDDR COMAND)))
          (SETQ FIELDS (STRCAT FIELDS " "))
          (SETQ FIELDS (STRCAT FIELDS I)))
    (INPUT FIELDS)))
;;
(defun sqlMain (SQL) 
    (TRY 
        (LET ((COMAND (SPLIT SQL)))
             (COND 
               ((AND (EQ (CAR COMAND) "CREATE")
                     (EQ (CADR COMAND) "TABLE")
                     (ATOM (INPUT (CADDR COMAND)))
                     (LISTP (FIELDS COMAND)))
                  (SQLCREATE (INPUT (CADDR COMAND)) (FIELDS COMAND)))
               ((AND (EQ (CAR COMAND) "INSERT") 
                     (EQ (CADR COMAND) "INTO")
                     (ATOM (INPUT (NTH 2 COMAND))) 
                     (EQ (NTH 3 COMAND) "VALUES") 
                     (LISTP (SQLVALUES COMAND)))
                  (SQLINSERT (INPUT (CADDR COMAND)) (SQLVALUES COMAND)))
               ((AND (EQ (CAR COMAND) "DROP") 
                     (EQ (CADR COMAND) "TABLE") 
                     (ATOM (INPUT (CADDR COMAND)))
                     (EQ (NTH 3 COMAND) (QUOTE NIL)))
                  (SQLDROP (INPUT (CADDR COMAND))))
               ((AND (EQ (CAR COMAND) "SELECT")
                     (LISTP (CADR COMAND)) 
                     (EQ (CADDR COMAND) "FROM" (ATOM (CADDDR COMAND))))
                  (SQLSELECT (CADDDR COMAND) (CADR COMAND) (QUOTE (1 = 1))))
               ((AND (EQ (CAR COMAND) "SELECT") 
                     (EQ (CADR COMAND) "*") 
                     (EQ (CADDR COMAND) "FROM" (ATOM (CADDDR COMAND))))
                  (PRINTLINE (CADDDR COMAND))
                  (PRINTLINE (ALLCOLUMNS (INPUT (CADDDR COMAND))))
                  (PRINTLINE (NTH 5 COMAND))
                  (SQLSELECT (CADDDR COMAND) 
                             (ALLCOLUMNS (INPUT (CADDDR COMAND))) 
                             (QUOTE (1 = 1))))  ;; ??? Что это ??? (БЛ)
               ((AND (EQ (CAR COMAND) "SELECT")
                     (LISTP (CADR COMAND)) 
                     (EQ (CADDR COMAND) "FROM") ;; !!! тут не было скобки (БЛ)
                     (ATOM (CADDDR COMAND))
                     (EQ (NTH 4 COMAND) "WHERE")) ;; !!! Тут пришлось убрать скобку !!!
                 (SQLSELECT (CADDDR COMAND) (CADR COMAND) (WHERE SQL))) ;; !!! Тут пришлось убрать скобку !!!
               ((AND (EQ (CAR COMAND) "SELECT")
                     (EQ (CADR COMAND) "*")
                     (EQ (CADDR COMAND) "FROM") ;; !!! Добавил скобку !!! 
                     (ATOM (CADDDR COMAND)) 
                     (EQ (NTH 3 COMAND) "WHERE")) ;; !!! Тут пришлось убрать скобку !!!
                 (SQLSELECT (CADDDR COMAND) (ALLCOLUMNS (INPUT (CADDDR COMAND))) (WHERE SQL)))
               ((AND (EQ (CAR COMAND) "DELETE")
                     (LISTP (CADR COMAND))
                     (EQ (CADDR COMAND) "FROM") ;; !!! Добавил скобку !!!
                     (ATOM (CADDDR COMAND))) ;; !!! Тут пришлось убрать скобку !!!
                 (SQLDELETE (CADDDR COMAND) (CADR COMAND) (QUOTE (1 = 1)))) ;; ??? Что это ???
               ((AND (EQ (CAR COMAND) "DELETE") (EQ (CADR COMAND) "*") 
                     (EQ (CADDR COMAND) "FROM" (ATOM (CADDDR COMAND))))
                 (SQLDELETE (CADDDR COMAND) (ALLCOLUMNS (INPUT (CADDDR COMAND))) (QUOTE (1 = 1))))
               ((AND (EQ (CAR COMAND) "DELETE")
                     (LISTP (CADR COMAND))
                     (EQ (CADDR COMAND) "FROM")
                     (ATOM (CADDDR COMAND))
                     (EQ (NTH 4 COMAND) "WHERE")) ;; !!!
                (SQLDELETE (CADDDR COMAND) (CADR COMAND) (WHERE SQL)))
               ((AND (EQ (CAR COMAND) "DELETE") 
                     (EQ (CADR COMAND) "*")
                     (EQ (CADDR COMAND) "FROM") 
                     (ATOM (CADDDR COMAND))
                     (EQ (NTH 4 COMAND) "WHERE")) ;; !!!
                (SQLDELETE (CADDDR COMAND) (ALLCOLUMNS (INPUT (CADDDR COMAND))) (WHERE SQL)))
               (T   (PRINTSLINE "Неверный синтаксис.") (QUOTE SQL_ERR))))
    EXCEPT 
           (PROGN  
                  (PRINTSLINE "Неверный синтаксис.")
                  (QUOTE SQL_ERR))))
                 
;;
(defun help NIL 
 (PRINTSLINE "Чтобы создать таблицу: create table 'название таблицы' (('название столбца' 'тип данных в столбце') (... ...) ...)")
 (PRINTLINE "") 
 (PRINTSLINE "Чтобы добавить строку в таблицу: insert into 'название таблицы' values ('значение поля первого столбца' 'значение поля второго столбца' ...)")
 (PRINTLINE "") 
 (PRINTSLINE "Чтобы удалить файл с таблицей: drop table 'название таблицы'")
 (PRINTLINE "") 
 (PRINTSLINE "Чтобы вывести нужные столбцы: select ('название столбца, поле которого будет выведено' 'название столбца, поле которого будет выведено' ...) from 'название таблицы'")
 (PRINTLINE "") 
 (PRINTSLINE "Чтобы вывести нужные поля: select ('название столбца, поля которого будут выведены' 'название столбца, поле которого будет выведено' ...) from 'название таблицы' where ('условие для фильтрации строк: a > 0, например (!!!если условий несколько, то нужно каждое обернуть в скобки!!!)' or/and 'условие для фильтрации строк: b like f, например' ...)")
 (PRINTLINE "") 
 (PRINTSLINE "Чтобы удалить ненужные столбцы: delete ('название столбца, поля которого будут удалены' 'название столбца, поле которого будет выведено' ...) from 'название таблицы'")
 (PRINTLINE "") 
 (PRINTSLINE "Чтобы удалить ненужные поля: delete ('название столбца, поле которого будет удалено' 'название столбца, поле которого будет удалено' ...) from 'название таблицы' where ('условие для фильтрации строк: a > 0, например (!!!если условий несколько, то нужно каждое обернуть в скобки!!!)' or/and 'условие для фильтрации строк: b like f, например' ...)")
 (PRINTLINE "") 
 (PRINTSLINE "Чтобы вернуться в компилятор: sqlStop")) 
;;
(defun sqlStart NIL 
  (CLS) 
  (PRINTSLINE "SQL реализованный на LISP v1.0")
  (PRINTSLINE "Введите help, чтобы узнать верный синтаксис реализованных команд")
  (LOOP 
        (LET ((SQL (READ T)))
          (COND ((EQ SQL "sqlStop") (RETURN (QUOTE SQL_OK)))
                ((EQ SQL "help") (HELP)) (T (SQLMAIN SQL)))))) 
;;
(defun share (LINE) 
    (LET ((FIELD "") 
          (FIELDS NIL) 
          (LINE (CDR (EXPLODE LINE))))
      (ITER (FOR I IN LINE) 
            (IF (EQ I (QUOTE &DQ)) (RETURN FIELDS) 
                (IF (EQ I (QUOTE &DT)) 
                    (SETQ FIELD (STRCAT FIELD "."))
                    (IF (EQ I (QUOTE |))
                        (PROGN 
                            (COLLECTING (INPUT FIELD) INTO FIELDS) (SETQ FIELD ""))
                        (SETQ FIELD (STRCAT FIELD (OUTPUT I)))))))
      FIELDS))
;;
(defun sqlSelect (TABLENAME COLUMNS WHERE)
    (TRY 
        (LET ((TABLE (GENSYM (QUOTE FI)))
              (X NIL))
           (FILOPEN TABLE (STRCAT (OUTPUT TABLENAME) ".dat") 0)
           (LET ((RESOUT "") 
                 (RES NIL) 
                 (HEADING (FILGETLINE TABLE)) 
                 (X NIL) 
                 (FORMULA (INF2PREF (CAR (PARSE (OUTPUT WHERE))))))
             (ITER (FOR I FROM 0 TO (LEN (INPUT HEADING)))
                   (COLLECTING (LIST (CAR (NTH I (INPUT HEADING))) I) INTO X))
             (LOOP 
                  (LET ((VARTAB NIL) 
                        (LINE (FILGETLINE TABLE)))
                    (IF (EQ LINE (QUOTE NIL))
                        (RETURN (QUOTE SQL_OK))
                        (PROGN 
                              (ITER (FOR N IN X) (COLLECTING (LIST (CAR N) (NTH (CADR N) (SHARE LINE))) INTO VARTAB))
                    (IF (EVAL (SUBST FORMULA VARTAB))
                        (SETQ RES (CONS LINE RES))
                        (SETQ RES RES))))))
             (ITER (FOR I IN (REVERSE RES)) 
                   (ITER (FOR J IN X) 
                         (COND ((MEMBER (CAR J) COLUMNS) 
                                (SETQ RESOUT (STRCAT RESOUT (NTH (CADR J) (SHARE I)))) 
                                (SETQ RESOUT (STRCAT RESOUT "|")))))
                   (PRINTSLINE RESOUT) 
                   (SETQ RESOUT "")))
           (FILCLOSE TABLE))
    EXCEPT 
           (PRINTSLINE (STRCAT "Таблица " (OUTPUT TABLENAME) " не " "существует.")))
   (QUOTE SQL_OK))
;;
(defun where (CONDITION) 
   (LET ((X (CDR (CDDDDR CONDITION)))
         (RES ""))
     (ITER (FOR I IN X) (SETQ RES (STRCAT RES I))) (INPUT RES)))
;;
(defun allColumns (TABLENAME) 
    (PROGN (LET ((FI (GENSYM (QUOTE FI)))
                 (COLUMNS NIL))
             (FILOPEN FI (STRCAT (OUTPUT TABLENAME) ".dat") 0)
             (ITER (FOR I IN (INPUT (FILGETLINE FI))) (COLLECTING (CAR I) INTO COLUMNS))
             (FILCLOSE FI) COLUMNS)))
;;
(defun mem (SUBSTR STR) 
    (LET ((STR (SPLIT STR)) 
          (SUBSTR (STRUCASE SUBSTR)))
      (ITER (FOR I IN STR) (EQ SUBSTR STR))))
;;
(defun sqlDelete (TABLENAME COLUMNS WHERE)
   (TRY 
       (LET ((TABLE (GENSYM (QUOTE FI)))
             (X NIL))
         (FILOPEN TABLE (STRCAT (OUTPUT TABLENAME) ".dat") 0)
         (LET ((RESOUT "") 
               (RES NIL) 
               (HEADING (FILGETLINE TABLE))
               (X NIL)
               (FORMULA (INF2PREF WHERE)))
           (PRINTLINE HEADING) 
           (ITER (FOR I FROM 0 TO (LEN (INPUT HEADING)))
                 (COLLECTING (LIST (CAR (NTH I (INPUT HEADING))) I) INTO X))
           (LOOP 
                 (LET ((VARTAB NIL) 
                       (LINE (FILGETLINE TABLE)))
                   (IF (EQ LINE (QUOTE NIL))
                       (RETURN (QUOTE SQL_OK))
                       (PROGN 
                             (ITER (FOR N IN X) 
                                   (COLLECTING (LIST (CAR N) (NTH (CADR N) (SHARE LINE))) INTO VARTAB))
                             (IF (NOT (EVAL (SUBST FORMULA VARTAB)))
                                 (SETQ RES (CONS LINE RES))
                                 (QUOTE SQL_OK))))))
           (FILCLOSE TABLE)
           (LET ((TABLE (GENSYM (QUOTE FI))))
                (PROGN (FILOPEN TABLE (STRCAT (OUTPUT TABLENAME) ".dat") 1) 
                       (FILPUTLINE TABLE HEADING) 
                       (ITER (FOR I IN (REVERSE RES))
                             (ITER (FOR J IN X) 
                                   (COND ((MEMBER (CAR J) COLUMNS)
                                          (SETQ RESOUT (STRCAT RESOUT (NTH (CADR J) (SHARE I))))
                                          (SETQ RESOUT (STRCAT RESOUT "|")))))
                             (FILPUTLINE TABLE RESOUT)
                             (SETQ RESOUT ""))
                       (FILCLOSE TABLE)))))
    EXCEPT 
          (PRINTSLINE (STRCAT "Таблица " (OUTPUT TABLENAME) " не" " существует.")))
          (QUOTE SQL_OK))
;;
(defun splitSql (SQL) 
   (LET ((RESOUT NIL)
         (RES "") 
         (SQL (SPLIT SQL)))
     (ITER (FOR J FROM 0 TO (LEN SQL))
           (IF (MEMBER (QUOTE &LPAR) (EXPLODE (NTH J SQL)))
               (ITER (FOR I FROM (+ J 1) TO (LEN SQL))
                     (IF (MEMBER (QUOTE &RPAR) (EXPLODE (NTH I SQL)))
                         (PROGN (RETURN (COLLECTING (STRCAT RES " " (NTH I SQL)) INTO RESOUT)) ;; это непонятно... (БЛ)
                                (SETQ RES ""))
                         (SETQ RES (STRCAT RES " " (NTH I SQL)))))
               (COLLECTING (NTH J SQL) INTO RESOUT)))
     RESOUT))