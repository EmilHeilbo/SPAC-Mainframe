SANCT *    Copybook representing sanctioned individuals
       10  SANCT-ID            PIC X(5)  VALUE SPACES.
       10  SANCT-NAME          PIC X(20) VALUE SPACES.
       10  SANCT-ALIASES       OCCURS 5 TIMES INDEXED BY IX.
       15  SANCT-ALIAS         PIC X(20) VALUE SPACES.
       10  SANCT-DOB           PIC X(10) VALUE SPACES.
       10  SANCT-COUNTRY       PIC X(2)  VALUE SPACES.
