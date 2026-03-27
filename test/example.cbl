*> ============================================================
      *> PROGRAMME COBOL - INSTRUCTIONS DE BASE
      *> ============================================================
       IDENTIFICATION DIVISION.
           PROGRAM-ID. BASICS.
           AUTHOR.     Noemie.

      *> ============================================================
      *> DECLARATION DES FICHIERS
      *> ============================================================
       ENVIRONMENT DIVISION.
           CONFIGURATION SECTION.
           SOURCE-COMPUTER. ANY-COMPUTER.
           OBJECT-COMPUTER. ANY-COMPUTER.

      *> ============================================================
      *> DECLARATION DES VARIABLES
      *> ============================================================
       DATA DIVISION.
           WORKING-STORAGE SECTION.

      *> --- Types numériques ---
           01 WS-ENTIER         PIC 9(3)   VALUE 0.
           01 WS-DECIMAL        PIC 9(3)V99 VALUE 0.
           01 WS-SIGNE          PIC S9(5)  VALUE -42.
           01 WS-COMPTEUR       PIC 9(2)   VALUE 1.

      *> --- Chaîne de caractères ---
           01 WS-NOM            PIC X(20)  VALUE SPACES.
           01 WS-MESSAGE        PIC X(50)  VALUE SPACES.

      *> --- Structure (record) ---
           01 WS-PERSONNE.
               05 WS-PRENOM     PIC X(15)  VALUE SPACES.
               05 WS-AGE        PIC 9(3)   VALUE 0.
               05 WS-VILLE      PIC X(20)  VALUE SPACES.

      *> --- Tableau ---
           01 WS-TABLEAU.
               05 WS-CASE       PIC 9(3) OCCURS 5 TIMES VALUE 0.

      *> --- Indicateurs ---
           01 WS-FLAG           PIC 9(1)   VALUE 0.
               88 CONTINUER               VALUE 1.
               88 ARRETER                 VALUE 0.

      *> ============================================================
       PROCEDURE DIVISION.

      *> ------------------------------------------------------------
      *> MOVE : affectation de valeurs
      *> ------------------------------------------------------------
           MOVE "Alice"         TO WS-PRENOM
           MOVE 30              TO WS-AGE
           MOVE "Paris"         TO WS-VILLE
           MOVE 1               TO WS-FLAG

      *> ------------------------------------------------------------
      *> DISPLAY : affichage
      *> ------------------------------------------------------------
           DISPLAY "===== INSTRUCTIONS DE BASE ====="
           DISPLAY "Prenom : " WS-PRENOM
           DISPLAY "Age    : " WS-AGE
           DISPLAY "Ville  : " WS-VILLE

      *> ------------------------------------------------------------
      *> COMPUTE / ADD / SUBTRACT / MULTIPLY / DIVIDE
      *> ------------------------------------------------------------
           MOVE 10              TO WS-ENTIER
           ADD 5                TO WS-ENTIER           *> 15
           SUBTRACT 3           FROM WS-ENTIER         *> 12
           MULTIPLY 2           BY WS-ENTIER           *> 24
           DIVIDE 4             INTO WS-ENTIER         *> 6
           COMPUTE WS-DECIMAL = WS-ENTIER * 1.5        *> 9.00

           DISPLAY "Calculs  : " WS-ENTIER
           DISPLAY "Décimal  : " WS-DECIMAL

      *> ------------------------------------------------------------
      *> IF / ELSE / END-IF : condition
      *> ------------------------------------------------------------
           IF WS-AGE > 18
               DISPLAY "Majeur"
           ELSE
               DISPLAY "Mineur"
           END-IF

      *> ------------------------------------------------------------
      *> EVALUATE : switch/case
      *> ------------------------------------------------------------
           EVALUATE WS-VILLE
               WHEN "Paris"    DISPLAY "Capitale"
               WHEN "Lyon"     DISPLAY "2eme ville"
               WHEN OTHER      DISPLAY "Autre ville"
           END-EVALUATE

      *> ------------------------------------------------------------
      *> PERFORM : boucle (UNTIL)
      *> ------------------------------------------------------------
           MOVE 1 TO WS-COMPTEUR
           PERFORM UNTIL WS-COMPTEUR > 5
               MOVE WS-COMPTEUR TO WS-CASE(WS-COMPTEUR)
               ADD 1 TO WS-COMPTEUR
           END-PERFORM

      *> ------------------------------------------------------------
      *> PERFORM : boucle (TIMES)
      *> ------------------------------------------------------------
           MOVE 1 TO WS-COMPTEUR
           PERFORM 5 TIMES
               DISPLAY "Case(" WS-COMPTEUR ") = " WS-CASE(WS-COMPTEUR)
               ADD 1 TO WS-COMPTEUR
           END-PERFORM

      *> ------------------------------------------------------------
      *> PERFORM : appel de paragraphe
      *> ------------------------------------------------------------
           PERFORM AFFICHER-RESUME

      *> ------------------------------------------------------------
      *> STRING : concaténation
      *> ------------------------------------------------------------
           STRING "Bonjour " DELIMITED SIZE
                  WS-PRENOM  DELIMITED SPACE
                  " !"       DELIMITED SIZE
               INTO WS-MESSAGE
           DISPLAY WS-MESSAGE

      *> ------------------------------------------------------------
      *> INSPECT : comptage / remplacement dans une chaîne
      *> ------------------------------------------------------------
           INSPECT WS-VILLE
               TALLYING WS-ENTIER FOR ALL "a"

      *> ------------------------------------------------------------
      *> FIN DU PROGRAMME
      *> ------------------------------------------------------------
           STOP RUN.

      *> ============================================================
      *> PARAGRAPHE APPELÉ PAR PERFORM
      *> ============================================================
       AFFICHER-RESUME.
           DISPLAY "--- Résumé ---"
           DISPLAY WS-PRENOM " / " WS-AGE " ans / " WS-VILLE.