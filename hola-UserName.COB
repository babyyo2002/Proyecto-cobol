       IDENTIFICATION DIVISION.
       PROGRAM-ID. HolaUsuario.

       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.
       01 USER-NAME      PIC X(50) VALUE SPACES.

       PROCEDURE DIVISION.
           PERFORM Get-User-Name
           PERFORM Display-Greeting
           STOP RUN.

       Get-User-Name.
           DISPLAY "Por favor, introduce tu nombre: "
           ACCEPT USER-NAME.

       Display-Greeting.
           DISPLAY "HOLA " USER-NAME.
