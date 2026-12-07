       IDENTIFICATION DIVISION.
       PROGRAM-ID. SPEEDCALC.

       ENVIRONMENT DIVISION.

       DATA DIVISION.
       WORKING-STORAGE SECTION.

       01 WS-INPUT-RPM           PIC 9(5) VALUE ZEROS.
       01 WS-INPUT-GEAR-RATIO    PIC 9(3)V99 VALUE ZEROS.
       01 WS-INPUT-FINAL-DRIVE   PIC 9(3)V99 VALUE ZEROS.

       01 WS-SECTION-WIDTH       PIC 9(3) VALUE 205.
       01 WS-ASPECT-RATIO        PIC 9(2) VALUE 55.
       01 WS-RIM-INCHES          PIC 9(2) VALUE 16.
       01 WS-MM-PER-INCH         PIC 9(3) VALUE 254.

       01 WS-SIDEWALL-H            PIC 9(3)V99 VALUE ZEROS.
       01 WS-RIM-MM              PIC 9(4)V99 VALUE ZEROS.
       01 WS-TIRE-DIAMETER       PIC 9(4)V99 VALUE ZEROS.
       01 WS-CIRCUMFERENCE-MM    PIC 9(5)V99 VALUE ZEROS.
       01 WS-CIRCUMFERENCE-M     PIC 9(4)V999 VALUE ZEROS.

       01 WS-PI                  PIC 9(4)V9999 VALUE 3.1416.
       01 WS-TOTAL-RATIO         PIC 9(4)V99 VALUE ZEROS.
       01 WS-WHEEL-RPM           PIC 9(5)V99 VALUE ZEROS.
       01 WS-SPEED-KMH           PIC 9(5)V99 VALUE ZEROS.
       01 WS-SPEED-MPH           PIC 9(5)V99 VALUE ZEROS.

       01 WS-DISP-GEAR-RATIO     PIC ZZ9.99.
       01 WS-DISP-FINAL-DRIVE    PIC ZZ9.99.
       01 WS-DISP-TIRE-DIA-MM    PIC ZZZ9.99.
       01 WS-DISP-CIRC-M         PIC ZZZ9.999.
       01 WS-DISP-WHEEL-RPM      PIC ZZZ9.99.
       01 WS-DISP-KMH            PIC ZZZ99.99.
       01 WS-DISP-MPH            PIC ZZZ99.99.
       01 WS-ANSWER              PIC X VALUE SPACES.
       01 WS-TEMP-CHAR           PIC X VALUE SPACES.

       PROCEDURE DIVISION.
       MAIN-LOGIC.
           PERFORM GET-INPUT
           PERFORM CALCULATE-TIRE
           PERFORM CALCULATE-SPEED
           PERFORM DISPLAY-RESULTS
           PERFORM ASK-AGAIN
           PERFORM UNTIL WS-ANSWER NOT = 'Y'
               PERFORM GET-INPUT
               PERFORM CALCULATE-TIRE
               PERFORM CALCULATE-SPEED
               PERFORM DISPLAY-RESULTS
               PERFORM ASK-AGAIN
           END-PERFORM
           DISPLAY "Goodbye!"
           STOP RUN.

       CALCULATE-TIRE.
           COMPUTE WS-SIDEWALL-H =
               (WS-SECTION-WIDTH * WS-ASPECT-RATIO)
               / 100

           COMPUTE WS-RIM-MM =
               (WS-RIM-INCHES * WS-MM-PER-INCH)
               / 10

           COMPUTE WS-TIRE-DIAMETER =
               WS-RIM-MM + (WS-SIDEWALL-H * 2)

           COMPUTE WS-CIRCUMFERENCE-MM =
               WS-PI * WS-TIRE-DIAMETER

           COMPUTE WS-CIRCUMFERENCE-M =
               WS-CIRCUMFERENCE-MM / 1000

           DISPLAY "Tire 205/55R16:"
           DISPLAY "  Diameter:  " WS-TIRE-DIAMETER
               " mm"
           DISPLAY "  Circumference: " WS-CIRCUMFERENCE-M
               " m"
           DISPLAY " "
           EXIT.

       GET-INPUT.
           MOVE ZEROS TO WS-INPUT-RPM
           MOVE ZEROS TO WS-INPUT-GEAR-RATIO
           MOVE ZEROS TO WS-INPUT-FINAL-DRIVE

           DISPLAY "=============================="
           DISPLAY "  VEHICLE SPEED CALCULATOR"
           DISPLAY "  Tire: 205/55R16"
           DISPLAY "=============================="
           DISPLAY " "
           DISPLAY "Enter engine RPM (e.g. 3000): "
           ACCEPT WS-INPUT-RPM
           DISPLAY "Enter gear ratio (e.g. 3.42): "
           ACCEPT WS-INPUT-GEAR-RATIO
           DISPLAY "Enter final drive ratio (e.g. 2.73): "
           ACCEPT WS-INPUT-FINAL-DRIVE
           EXIT.

       CALCULATE-SPEED.
           COMPUTE WS-TOTAL-RATIO =
               WS-INPUT-GEAR-RATIO * WS-INPUT-FINAL-DRIVE

           COMPUTE WS-WHEEL-RPM =
               WS-INPUT-RPM / WS-TOTAL-RATIO

           COMPUTE WS-SPEED-KMH =
               (WS-WHEEL-RPM * WS-CIRCUMFERENCE-M * 60) / 1000

           COMPUTE WS-SPEED-MPH =
               WS-SPEED-KMH * 0.62137

           EXIT.

       DISPLAY-RESULTS.
           MOVE WS-INPUT-GEAR-RATIO
               TO WS-DISP-GEAR-RATIO
           MOVE WS-INPUT-FINAL-DRIVE
               TO WS-DISP-FINAL-DRIVE
           MOVE WS-TIRE-DIAMETER
               TO WS-DISP-TIRE-DIA-MM
           MOVE WS-CIRCUMFERENCE-M
               TO WS-DISP-CIRC-M
           MOVE WS-WHEEL-RPM
               TO WS-DISP-WHEEL-RPM
           MOVE WS-SPEED-KMH
               TO WS-DISP-KMH
           MOVE WS-SPEED-MPH
               TO WS-DISP-MPH

           DISPLAY "=============================="
           DISPLAY "  RESULTS"
           DISPLAY "=============================="
           DISPLAY "  Engine RPM:    " WS-INPUT-RPM
           DISPLAY "  Gear ratio:    " WS-DISP-GEAR-RATIO
           DISPLAY "  Final drive:   " WS-DISP-FINAL-DRIVE
           DISPLAY "  Total ratio:   " WS-TOTAL-RATIO
           DISPLAY "  Wheel RPM:     " WS-DISP-WHEEL-RPM
           DISPLAY " "
           DISPLAY "  Speed: " WS-DISP-KMH
               " km/h  (" WS-DISP-MPH
               " mph)"
           DISPLAY "=============================="
           DISPLAY " "
           EXIT.

       ASK-AGAIN.
           DISPLAY "Run another calculation? (Y/N): "
           ACCEPT WS-ANSWER
           IF WS-ANSWER EQUAL 'Y' OR WS-ANSWER EQUAL 'y'
                   MOVE "Y" TO WS-ANSWER
                   CONTINUE
           ELSE
                   MOVE 'N' TO WS-ANSWER
           END-IF
           EXIT.
