C              
      SUBROUTINE Y12MA (N, Z, A, SNR, NN, RNR, NN1, PIVOT, HA,
     1                  IHA, AFLAG, IFLAG, B, IFAIL)
C
C     REAL*8/INTEGER*4(4-ARRAY)
C
      IMPLICIT REAL*8 (A-B,G,P,T-Y), INTEGER*4 (C,F,H-N,R-S,Z)
      REAL*8 A(NN), PIVOT(N), AFLAG(8), B(N)
      INTEGER*4 SNR(NN), RNR(NN1), HA(IHA,11), IFLAG(10)
      AFLAG(1)=16.
      AFLAG(2)=1.D-12
      AFLAG(3)=1.D+16
      AFLAG(4)=1.D-12
      IFLAG(2)=2
C     IFLAG(3)=1
C     IFLAG(4)=0
C     IFLAG(5)=1
      CALL Y12MB (N,Z,A,SNR,NN,RNR,NN1,HA,IHA,AFLAG,IFLAG,IFAIL)
      IF(IFAIL.NE.0)GO TO 1
      CALL Y12MC (N,Z,A,SNR,NN,RNR,NN1,PIVOT,B,HA,IHA,AFLAG,IFLAG,
     1 IFAIL)
      IF(IFAIL.NE.0)GO TO 1
      CALL Y12MD (N,A,NN,B,PIVOT,SNR,HA,IHA,IFLAG,IFAIL)
1     RETURN
      END
      SUBROUTINE Y12MB (N, Z, A, SNR, NN, RNR, NN1, HA, IHA, AFLAG,
     1 IFLAG,IFAIL)
C
C
C  THE NON-ZERO ELEMENTS OF A SPARSE MATRIX A ARE PREPARED  IN ORDER TO
C  SOLVE THE SYSTEM AX=B BY USE OF SPARSE MATRIX TECHNIQUE/
C
C
      IMPLICIT REAL*8(A-B,G,P,T-Y),INTEGER*4(C,F,H-N,R-S,Z)
      REAL*8 A(NN), AFLAG(8)
      INTEGER*4 SNR(NN), RNR(NN1), HA(IHA,11), IFLAG(10)
      MODE=IFLAG(4)
      IFAIL=0
      IF(N.LT.2)IFAIL=12
      IF(Z.LE.0)IFAIL=13
      IF(NN.LT.2*Z)IFAIL=5
      IF(NN1.LT.Z)IFAIL=6
      IF(IFAIL.EQ.0.AND.N.GT.Z)IFAIL=14
      IF(IHA.LT.N)IFAIL=15
      IF(MODE.LT.0)IFAIL=16
      IF(MODE.GT.2)IFAIL=16
      IF(IFAIL.NE.0) GO TO 22
      GT1=0.0
      DO 10 I=1,N
      HA(I,2)=0
      HA(I,3)=0
   10 HA(I,6)=0
C
C  FIND THE NUMBER OF THE NON-ZERO ELEMENTS IN EACH ROW AND COLUMN;MOVE
C  THE NON-ZERO ELEMENTS IN THE END OF THE ARRAYS A AND SNR;FIND THE
C  LARGEST NON-ZERO ELEMENT IN A(IN ABSOLUTE VALUE).
C
      DO 20 I=1,Z
      T=DABS(A(I))
      L3=RNR(I)
      L4=SNR(I)
      IF(L4.GT.N.OR.L4.LT.1)IFAIL=24
      IF(L3.GT.N.OR.L3.LT.1)IFAIL=25
      HA(L3,3)=HA(L3,3)+1
      HA(L4,6)=HA(L4,6)+1
      IF(T.GT.GT1)GT1=T
      A(Z+I)=A(I)
   20 SNR(Z+I)=SNR(I)
      IF(IFAIL.GT.0)GO TO 22
C
C  STORE THE INFORMATION OF THE ROW STARTS(IN HA(I,1))AND OF THE COLUMN
C  STARTS(IN HA(I,4)).
C
      L1=1
      L2=1
      DO 40 I=1,N
      L3=HA(I,3)
      L4=HA(I,6)
      IF(L3.GT.0)GO TO 21
      IFAIL=17
      GO TO 22
   21 IF(L4.GT.0)GO TO 23
      IFAIL=18
      GO TO 22
   23 IF(MODE.EQ.2)GO TO 30
      HA(I,9)=L3
      HA(I,10)=L4
      HA(I,11)=0
      HA(L3,2)=HA(L3,2)+1
      HA(I,5)=L3
   30 HA(I,1)=L1
      HA(I,4)=L2
      L1=L1+L3
      L2=L2+L4
      HA(I,3)=0
   40 HA(I,6)=0
C
C  STORE THE NON-ZERO ELEMENTS OF MATRIX A(ORDERED IN ROWS) IN THE
C  FIRST Z LOCATIONS OF THE ARRAY A.DO THE SAME FOR THEIR COLUMN NUMBERS
C
      DO 50 I=1,Z
      L1=Z+I
      L3=RNR(I)
      L2=HA(L3,1)+HA(L3,3)
      A(L2)=A(L1)
      SNR(L2)=SNR(L1)
   50 HA(L3,3)=HA(L3,3)+1
C
C  STORE THE ROW NUMBERS OF THE NON-ZERO ELEMENTS ORDERED BY COLUMNS IN
C  THE FIRST Z LOCATIONS OF THE ARRAY RNR. STORE INFORMATION ABOUT ROW
C  ENDS(IN HA(I,3)).
C
      L4=1
      DO 70 I=1,N
      IF(MODE.EQ.2)GO TO 60
      IF(HA(I,2).EQ.0)GO TO 60
      HA(I,11)=L4
      L4=L4+HA(I,2)
      HA(I,2)=HA(I,11)
   60 HA(I,3)=HA(I,1)+HA(I,3)-1
      L1=HA(I,1)
      L2=HA(I,3)
      DO 70 J=L1,L2
      L3=SNR(J)
      R=HA(L3,6)
      INDEX=HA(L3,4)+R
      RNR(INDEX)=I
      IF(R.EQ.0)GO TO 70
      IF(J.EQ.L1)GO TO 70
      IF(RNR(INDEX-1).NE.I)GO TO 70
      IFAIL=11
      GO TO 22
   70 HA(L3,6)=R+1
      DO 90 I=1,N
      IF(MODE.EQ.2)GO TO 80
      L3=HA(I,5)
      L5=HA(L3,2)
      HA(L5,8)=I
      HA(I,7)=L5
      HA(L3,2)=HA(L3,2)+1
   80 CONTINUE
   90 HA(I,6)=HA(I,4)+HA(I,6)-1
      AFLAG(6)=GT1
      IFLAG(6)=0
      IFLAG(7)=0
      IFLAG(8)=Z
      IFLAG(1) = -1
22    RETURN
      END
      SUBROUTINE Y12MC (N,Z,A,SNR,NN,RNR,NN1,PIVOT,B,HA,IHA,
     1 AFLAG,IFLAG,IFAIL)
C
C  SYSTENS OF LINEAR EQUATIONS ARE SOLVED BY USE OF SPARSE MATRIX TECH-
C  NIQUE AND BY GAUSSIAN ELIMINATION.
C
      IMPLICIT REAL*8(A-B,G,P,T-Y),INTEGER*4(C,F,H-N,R-S,Z)
      REAL*8 A(NN),B(N),PIVOT(N),AFLAG(8)
      INTEGER*4 SNR(NN),RNR(NN1),HA(IHA,11), IFLAG(10)
C
C  INFORMATION WHICH IS NECESSARY TO BEGIN THE ELIMINATION IS STORED.
C
      IFAIL=0
      IF(IFLAG(1).NE.-1)IFAIL=2
      IF(AFLAG(1).LT.1.0)AFLAG(1)=1.0005
      IF(AFLAG(3).LT.1.0D+5)AFLAG(3)=1.0D+5
      IF(AFLAG(4).LT.0.0)AFLAG(4)=-AFLAG(4)
      IF(IFLAG(2).LT.1)IFAIL=19
      IF(IFLAG(3).LT.0.OR.IFLAG(3).GT.2)IFAIL=20
      IF(IFLAG(5).LT.1.OR.IFLAG(5).GT.3)IFAIL=21
      IF(IFLAG(5).EQ.3)IFAIL=22
      IF(IFAIL.GT.0)GO TO 1110
      SNR(Z+1)=0
      RNR(Z+1)=0
      N8=N+1
      N7=N-1
      U=AFLAG(1)
      GRMIN=AFLAG(4)*AFLAG(6)
      ZZ=Z
C
C  USE THE INFORMATION ABOUT FILL-INS IF IT IS POSSIBLE.
C
      NR=N*N
      IF(IFLAG(4).NE.2)GO TO 100
      IF(IFLAG(10).GT.NN)GO TO 50
      L1=IFLAG(10)
      L5=L1+1
      IF(L5.LE.NN)SNR(L5)=0
      DO 40 I=1,N
      L=N8-I
      L2=HA(L,3)+1
      L3=L2-HA(L,1)
      DO 10 J=1,L3
      SNR(L5-J)=SNR(L2-J)
   10 A(L5-J)=A(L2-J)
      HA(L,3)=L1
      HA(L,1)=L5-L3
      L6=L1-L3
      L5=L5-HA(L,9)
      IF(L5.GT.L6)GO TO 30
      DO 20 J=L5,L6
   20 SNR(J)=0
   30 CONTINUE
   40 L1=L5-1
   50 IF(IFLAG(9).GT.NN1)GO TO 100
      L2=IFLAG(9)
      L5=L2+1
      IF(L5.LE.NN1)RNR(L5)=0
      DO 90 I=1,N
      L=N8-I
      L1=HA(L,6)+1
      L4=L1-HA(L,4)
      DO 60 J=1,L4
   60 RNR(L5-J)=RNR(L1-J)
      HA(L,4)=L5-L4
      HA(L,6)=L2
      L6=L2-L4
      L5=L5-HA(L,10)
      IF(L5.GT.L6)GO TO 80
      DO 70 J=L5,L6
   70 RNR(J)=0
   80 CONTINUE
   90 L2=L5-1
  100 R4=HA(N,3)
      R5=HA(N,6)
      AFLAG(7)=AFLAG(6)
      AFLAG(8)=AFLAG(6)
      DO 110 I=1,N
      PIVOT(I)=0.0
      HA(I,2)=HA(I,1)
  110 HA(I,5)=HA(I,4)
      INDEX=HA(N,8)
      SLUT=HA(INDEX,3)-HA(INDEX,2)+1
C
C  START OF GAUSSIAN ELIMINATION.
C
      DO 950 I=1,N7
      RR3=HA(I,2)
      RR4=HA(I,3)
      C1=HA(I,4)
      CR4=HA(I,6)
      IF(IFLAG(3).EQ.0)GO TO 350
      IF(IFLAG(4).NE.2)GO TO 120
      RROW=HA(I,7)
      RCOLL=HA(I,8)
      GO TO 220
  120 L4=HA(I,8)
      IF(IFLAG(3).EQ.1)GO TO 130
      RROW=L4
      RCOLL=RROW
      RPIVOT=I
      GO TO 170
  130 R=NR
      V=0.0
      INDEX=IFLAG(2)
      DO 160 KK=1,INDEX
      L1=I-1+KK
      IF(L1.GT.N)GO TO 170
      J=HA(L1,8)
      R7=HA(J,2)
      R8=HA(J,3)
      R9=R8-R7
      T=0.0
      DO 140 K=R7,R8
      TD=DABS(A(K))
  140 IF(T.LT.TD)T=TD
      T=T/U
      DO 160 K=R7,R8
      TD=DABS(A(K))
      IF(TD.LT.T)GO TO 150
      R6=SNR(K)
      R3=R9*(HA(R6,6)-HA(R6,5))
      IF(R3.GT.R)GO TO 150
      IF(R3.LT.R)GO TO 151
      IF(V.GE.TD)GO TO 150
  151 V=TD
      RROW=J
      RCOLL=R6
      R=R3
      RPIVOT=L1
  150 CONTINUE
  160 CONTINUE
  170 R3=HA(RCOLL,10)
      HA(RCOLL,10)=HA(I,10)
      HA(I,10)=R3
      R3=HA(RROW,9)
      HA(RROW,9)=HA(I,9)
      HA(I,9)=R3
C
C  REMOVE THE PIVOT ROW OF THE LIST WHERE THE ROWS ARE ORDERED BY
C  INCREASING NUMBERS OF NON-ZERO ELEMENTS.
C
      L1=0
      L=I
      L2=HA(L4,3)-HA(L4,2)+1
  180 L=L+1
      IF(L2.GT.L1)HA(L2,11)=L
      IF(L.GT.N)GO TO 190
      L5=HA(L,8)
      L3=HA(L5,3)-HA(L5,2)+1
      IF(RPIVOT.LT.L)GO TO 190
      HA(L4,7)=L
      HA(L,8)=L4
      L4=L5
      L1=L2
      L2=L3
      L3=N8
      GO TO 180
  190 IF(L2.EQ.L1)GO TO 200
      IF(L3.EQ.L2)GO TO 200
      HA(L2,11)=0
  200 L5=HA(I,7)
      IF(RROW.EQ.I)GO TO 210
      HA(L5,8)=RROW
      HA(RROW,7)=L5
  210 HA(I,7)=RROW
      HA(I,8)=RCOLL
C
C  ROW INTERCHANGES.
C
  220 IF(RROW.EQ.I)GO TO 290
      T=B(RROW)
      B(RROW)=B(I)
      B(I)=T
      DO 250 J=RR3,RR4
      L1=SNR(J)
      R=HA(L1,5)-1
      R10=HA(L1,6)
  240 R=R+1
      IF(RNR(R).NE.I)GO TO 240
      RNR(R)=RNR(R10)
  250 RNR(R10)=RROW
      RR3=HA(RROW,2)
      RR4=HA(RROW,3)
      DO 270 J=RR3,RR4
      L1=SNR(J)
      R=HA(L1,5)-1
  260 R=R+1
      IF(RNR(R).NE.RROW)GO TO 260
  270 RNR(R)=I
      DO 280 J=1,3
      R3=HA(RROW,J)
      HA(RROW,J)=HA(I,J)
  280 HA(I,J)=R3
C
C  COLUMN INTERCHANGES.
C
  290 IF(RCOLL.EQ.I)GO TO 350
      DO 310 J=C1,CR4
      L1=RNR(J)
      R=HA(L1,2)-1
      R10=HA(L1,3)
  300 R=R+1
      IF(SNR(R).NE.I)GO TO 300
      T=A(R10)
      A(R10)=A(R)
      A(R)=T
      SNR(R)=SNR(R10)
  310 SNR(R10)=RCOLL
      C1=HA(RCOLL,4)
      CR4=HA(RCOLL,6)
      DO 330 J=C1,CR4
      L1=RNR(J)
      R=HA(L1,2)-1
  320 R=R+1
      IF(SNR(R).NE.RCOLL)GO TO 320
  330 SNR(R)=I
      DO 340 J=4,6
      R3=HA(RCOLL,J)
      HA(RCOLL,J)=HA(I,J)
  340 HA(I,J)=R3
C
C END OF THE INTERCHANGES.
C THE ROW ORDERED LIST AND THE COLUMN ORDERED LIST ARE PREPARED TO
C BEGIN STEP I OF THE ELIMINATION.
C
  350 R9=RR4-RR3
      DO 360 RR=RR3,RR4
      IF(SNR(RR).EQ.I)GO TO 370
  360 CONTINUE
      IFAIL=9
      GO TO 1110
  370 V=A(RR)
      PIVOT(I)=V
      TD=DABS(V)
      IF(TD.LT.AFLAG(8))AFLAG(8)=TD
      IF(TD.GE.GRMIN)GO TO 380
      IFAIL=3
      GO TO 1110
  380 R2=HA(I,1)
      A(RR)=A(RR3)
      SNR(RR)=SNR(RR3)
      A(RR3)=A(R2)
      SNR(RR3)=SNR(R2)
      SNR(R2)=0
      Z=Z-1
      RR3=RR3+1
      HA(I,2)=RR3
      HA(I,1)=R2+1
      CR3=HA(I,5)
      IF(R9.LE.0)GO TO 431
      DO 430 J=RR3,RR4
      INDEX=SNR(J)
  430 PIVOT(INDEX)=A(J)
  431 R7=CR4-CR3+1
      DO 880 K=1,R7
      R1=RNR(CR3-1+K)
      IF(R1.EQ.I)GO TO 870
      I1=HA(R1,1)
      RR1=HA(R1,2)
      RR2=HA(R1,3)
      L2=RR2-RR1+1
      L=RR1-1
  390 L=L+1
      IF(SNR(L).NE.I)GO TO 390
      T=A(L)/V
      IF(IFLAG(5).EQ.2)GO TO 400
      A(L)=A(I1)
      SNR(L)=SNR(I1)
      SNR(I1)=0
      I1=I1+1
      HA(R1,1)=I1
      Z=Z-1
      GO TO 410
  400 A(L)=A(RR1)
      A(RR1)=T
      R3=SNR(RR1)
      SNR(RR1)=SNR(L)
      SNR(L)=R3
  410 RR1=RR1+1
      HA(R1,2)=RR1
      B(R1)=B(R1)-B(I)*T
      IF(R9.LE.0)GO TO 669
      R=RR1
      IF(R.GT.RR2)GO TO 470
      DO 460 L=R,RR2
      L1=SNR(L)
      TD=PIVOT(L1)
      IF(TD.EQ.0.0)GO TO 450
      PIVOT(L1)=0.0
      TD=A(L)-TD*T
      A(L)=TD
      TD1=DABS(TD)
      IF(TD1.GT.AFLAG(7))AFLAG(7)=TD1
      IF(TD1.GT.AFLAG(2))GO TO 450
C
C  TOO SMALL ELEMENT IS CREATED.REMOVE IT FROM THE LISTS.
C
      Z=Z-1
      A(L)=A(RR1)
      SNR(L)=SNR(RR1)
      A(RR1)=A(I1)
      SNR(RR1)=SNR(I1)
      SNR(I1)=0
      RR1=RR1+1
      I1=I1+1
      HA(R1,2)=RR1
      HA(R1,1)=I1
      R3=HA(L1,5)
      R2=R3-1
      L4=HA(L1,4)
      L5=RNR(L4)
      L6=RNR(R3)
  440 R2=R2+1
      IF(RNR(R2).NE.R1)GO TO 440
      RNR(R2)=L6
      RNR(R3)=L5
      RNR(L4)=0
      HA(L1,5)=R3+1
      HA(L1,4)=L4+1
  450 CONTINUE
  460 CONTINUE
  470 CONTINUE
      DO 750 J=1,R9
      R=RR3-1+J
      R2=SNR(R)
      TOL2=PIVOT(R2)
      PIVOT(R2)=A(R)
      IF(TOL2.EQ.0.0)GO TO 740
      TOL3=-TOL2*T
      TOL1=DABS(TOL3)
      IF(TOL1.LT.AFLAG(2))GO TO 740
      C2=HA(R2,4)
      CR2=HA(R2,6)
      CR1=HA(R2,5)
      LFR=RR2-I1+2
      LFC=CR2-C2+2
      IF(IFLAG(4).NE.1)GO TO 480
      IF(LFR.GT.HA(R1,9))HA(R1,9)=LFR
      IF(LFC.GT.HA(R2,10))HA(R2,10)=LFC
  480 IF(I1.EQ.1)GO TO 490
      IF(SNR(I1-1).EQ.0)GO TO 600
  490 IF(RR2.EQ.NN)GO TO 500
      IF(SNR(RR2+1).EQ.0)GO TO 580
  500 R10=NN-LFR
C
C  COLLECTION IN ROW ORDERED LIST.
C
      IF(R10.GE.R4)GO TO 560
      IFLAG(6)=IFLAG(6)+1
      DO 520  JJ=1,N
      L1=HA(JJ,3)
      IF(L1.LT.HA(JJ,1))GO TO 510
      HA(JJ,3)=SNR(L1)
      SNR(L1)=-JJ
  510 CONTINUE
  520 CONTINUE
      L3=0
      L4=1
      DO 550  JJ=1,R4
      IF(SNR(JJ).EQ.0)GO TO 540
      L3=L3+1
      IF(SNR(JJ).GT.0)GO TO 530
      L5=-SNR(JJ)
      SNR(JJ)=HA(L5,3)
      HA(L5,3)=L3
      L6=L4+HA(L5,2)-HA(L5,1)
      HA(L5,2)=L6
      HA(L5,1)=L4
      L4=L3+1
  530 A(L3)=A(JJ)
      SNR(L3)=SNR(JJ)
  540 CONTINUE
  550 CONTINUE
      R4=L3
      SNR(L3+1)=0
      RR3=HA(I,2)
      RR4=HA(I,3)
      I1=HA(R1,1)
      RR1=HA(R1,2)
      R=RR3-1+J
      IF(R10.GE.R4)GO TO 560
      IFAIL=5
      GO TO 1110
C
C FILL-IN TAKES PLACE IN THE ROW ORDERED LIST.
C
  560 R8=LFR-1
      RR2=R4+LFR
      IF(R8.LE.0)GO TO 579
      L3=I1-1
      DO 570 LL=1,R8
      L4=R4+LL
      L5=L3+LL
      A(L4)=A(L5)
      SNR(L4)=SNR(L5)
  570 SNR(L5)=0
  579 RR1=R4+RR1-I1+1
      HA(R1,3)=RR2
      HA(R1,2)=RR1
      I1=R4+1
      HA(R1,1)=I1
      L1=RR2
      GO TO 590
  580 RR2=RR2+1
      HA(R1,3)=RR2
      L1=RR2
      IF(RR2.LE.R4)GO TO 610
  590 R4=RR2
      IF(R4.LT.NN)SNR(R4+1)=0
      GO TO 610
  600 RR1=RR1-1
      I1=I1-1
      HA(R1,1)=I1
      HA(R1,2)=RR1
      L1=RR1
      SNR(I1)=SNR(L1)
      A(I1)=A(L1)
  610 A(L1)=TOL3
      SNR(L1)=SNR(R)
      TD=DABS(A(L1))
      IF(TD.GT.AFLAG(7))AFLAG(7)=TD
      Z=Z+1
      IF(IFLAG(8).LT.Z)      IFLAG(8)=Z
      IF(C2.EQ.1)GO TO 620
      IF(RNR(C2-1).EQ.0)GO TO 720
  620 IF(CR2.EQ.NN1)GO TO 630
      IF(RNR(CR2+1).EQ.0)GO TO 700
  630 R10=NN1-LFC
C
C  COLLECTION IN COLUMN ORDERED LIST.
C
      IF(R10.GE.R5)GO TO 680
      IFLAG(7)=IFLAG(7)+1
      DO 640  JJ=I,N
      L1=HA(JJ,6)
      HA(JJ,6)=RNR(L1)
  640 RNR(L1)=-JJ
      L3=0
      L4=1
      DO 670  JJ=1,R5
      IF(RNR(JJ).EQ.0)GO TO 660
      L3=L3+1
      IF(RNR(JJ).GT.0)GO TO 650
      L5=-RNR(JJ)
      RNR(JJ)=HA(L5,6)
      HA(L5,6)=L3
      L6=L4+HA(L5,5)-HA(L5,4)
      HA(L5,5)=L6
      HA(L5,4)=L4
      L4=L3+1
  650 RNR(L3)=RNR(JJ)
  660 CONTINUE
  670 CONTINUE
      R5=L3
      RNR(R5+1)=0
      C2=HA(R2,4)
      CR3=HA(I,5)
      CR4=HA(I,6)
      CR1=HA(R2,5)
      IF(R10.GE.R5)GO TO 680
      IFAIL=6
      GO TO 1110
C
C FILL-IN TAKES PLACE IN THE COLUMN ORDERED LIST.
C
  680 R8=LFC-1
      CR2=R5+LFC
      IF(R8.LE.0)GO TO 699
      L3=C2-1
      DO 690 L=1,R8
      L4=R5+L
      L5=L3+L
      RNR(L4)=RNR(L5)
  690 RNR(L5)=0
  699 CR1=R5+CR1-C2+1
      C2=R5+1
      HA(R2,6)=CR2
      HA(R2,4)=C2
      HA(R2,5)=CR1
      R=CR2
      GO TO 710
  700 CR2=CR2+1
      HA(R2,6)=CR2
      R=CR2
      IF(CR2.LE.R5)GO TO 730
  710 R5=CR2
      IF(R5.LT.NN1)RNR(R5+1)=0
      GO TO 730
  720 CR1=CR1-1
      C2=C2-1
      HA(R2,4)=C2
      HA(R2,5)=CR1
      R=CR1
      RNR(C2)=RNR(R)
  730 RNR(R)=R1
  740 CONTINUE
  750 CONTINUE
  669 IF(RR1.LE.RR2)GO TO 760
      IFAIL=7
      GO TO 1110
C
C  UPDATE THE INFORMATION IN THE LIST WHERE THE ROWS ARE ORDERED BY
C  INCREASING NUMBERS OF THE NON-ZERO ELEMENTS.
C
  760 IF(IFLAG(4).EQ.2)GO TO 870
      IF(IFLAG(3).EQ.0)GO TO 870
      L1=RR2-RR1+1
      IF(L1.EQ.L2)GO TO 870
      L6=HA(R1,7)
      L4=HA(L2,11)
      IF(L1.GT.L2)GO TO 820
      IF(L6.GT.L4)GO TO 780
      IF(L4.EQ.N)GO TO 770
      L=HA(L4+1,8)
      L5=HA(L,3)-HA(L,2)+1
      IF(L5.EQ.L2)GO TO 790
  770 HA(L2,11)=0
      GO TO 800
  780 L5=HA(L4,8)
      L3=HA(L6,8)
      HA(L4,8)=L3
      HA(L6,8)=L5
      HA(L5,7)=L6
      HA(L3,7)=L4
      L6=L4
  790 HA(L2,11)=L4+1
  800 IF(L4.EQ.I+1)GO TO 810
      L=HA(L6-1,8)
      L2=HA(L,3)-HA(L,2)+1
      L4=HA(L2,11)
      IF(L1.LT.L2)GO TO 780
  810 IF(L1.NE.L2)HA(L1,11)=L6
      GO TO 870
  820 IF(L6.GT.L4)GO TO 840
      IF(L4.EQ.N)GO TO 830
      L=HA(L4+1,8)
      L5=HA(L,3)-HA(L,2)+1
      IF(L5.EQ.L2)GO TO 840
  830 HA(L2,11)=0
  840 L2=L2+1
      IF(L2.LE.SLUT)GO TO 850
      L3=N
      SLUT=L1
      L2=L1
      GO TO 860
  850 L3=HA(L2,11)-1
      IF(L3.EQ.-1)GO TO 840
      IF(L2.GT.L1)L2=L1
  860 HA(L2,11)=L3
      L4=HA(L3,8)
      L7=HA(L6,8)
      HA(L3,8)=L7
      HA(L6,8)=L4
      HA(L7,7)=L3
      HA(L4,7)=L6
      L6=L3
      IF(L2.LT.L1)GO TO 840
  870 CONTINUE
  880 CONTINUE
      IF(R9.LE.0)GO TO 882
      DO 881 J=RR3,RR4
      INDEX=SNR(J)
  881 PIVOT(INDEX)=0.0
  882 CONTINUE
      CR3=HA(I,4)
      DO 890 J=CR3,CR4
  890 RNR(J)=0
      IF(R9.LE.0)GO TO 930
      L2=HA(I,2)-1
      DO 920 LL=1,R9
      R=SNR(L2+LL)
      R1=HA(R,5)
      R2=HA(R,6)
      IF(R2.GT.R1)GO TO 900
      IFAIL=8
      GO TO 1110
  900 HA(R,5)=R1+1
      R3=R1-1
  910 R3=R3+1
      IF(RNR(R3).NE.I)GO TO 910
      RNR(R3)=RNR(R1)
  920 RNR(R1)=I
  930 AFLAG(5)=AFLAG(7)/AFLAG(6)
      IF(AFLAG(5).LT.AFLAG(3))GO TO 940
      IFAIL=4
      GO TO 1110
  940 CONTINUE
  950 CONTINUE
C
C  PREPARATION TO BEGIN THE BACK SUBSTITUTION.
C
      INDEX=HA(N,2)
      PIVOT(N)=A(INDEX)
      A(INDEX)=0.0
      TD=DABS(PIVOT(N))
      IF(TD.GT.AFLAG(7))AFLAG(7)=TD
      IF(TD.LT.AFLAG(8))AFLAG(8)=TD
      IF(TD.GT.GRMIN)GO TO 960
      IFAIL=3
      GO TO 1110
  960 IF(IFLAG(4).NE.1)GO TO 1060
      IFLAG(10)=HA(N,9)
      IFLAG(9)=HA(N,10)
      DO 990 I=1,N7
      R1=N-I
      IFLAG(10)=IFLAG(10)+HA(R1,9)
      IFLAG(9)=IFLAG(9)+HA(R1,10)
      IF(IFLAG(3).EQ.0)GO TO 980
      DO 970 J=9,10
      R2=HA(R1,J-2)
      R6=HA(R2,J)
      HA(R2,J)=HA(R1,J)
  970 HA(R1,J)=R6
  980 CONTINUE
  990 CONTINUE
1060  CONTINUE
      AFLAG(5)=AFLAG(7)/AFLAG(6)
      IFLAG(1)=-2                        
 1110 Z=ZZ
      RETURN
      END
      SUBROUTINE Y12MD (N,A,NN,B,PIVOT,SNR,HA,IHA,IFLAG,IFAIL)
      IMPLICIT REAL*8(A-B,G,P,T-Y),INTEGER*4(C,F,H-N,R-S,Z)
      REAL*8 A(NN), PIVOT(N), B(N)
      INTEGER*4 SNR(NN), HA(IHA,11), IFLAG(10)
      IF(IFLAG(1).EQ.-2)GO TO 1000
      IFAIL=1
      GO TO 1110
1000  MODE=IFLAG(4)
      IPIV=IFLAG(3)
      N7=N-1
      STATE=IFLAG(5)
C
C  SOLVE THE SYSTEM WITH LOWER TRIANGULAR MATRIX  L  (IF THE
C  LU-FACTORIZATION IS AVAILABLE).
C
      IF(STATE.NE.3)GO TO 1051
      IF(IPIV.EQ.0)GO TO 1020
      DO 1010 I=1,N7
      L1=HA(I,7)
      T=B(L1)
      B(L1)=B(I)
      B(I)=T
1010  CONTINUE
1020  CONTINUE
      DO 1050 I=1,N
      RR1=HA(I,1)
      RR2=HA(I,2)-1
      IF(RR1.GT.RR2)GO TO 1040
      DO 1030 J=RR1,RR2
      L1=SNR(J)
 1030 B(I)=B(I)-A(J)*B(L1)
 1040 CONTINUE
 1050 CONTINUE
C
C  SOLVE THE SYSTEM WITH UPPER TRIAGULAR MATRIX.
C
 1051 N8=N+1
      DO 1090 I=1,N
      R1=N8-I
      RR1=HA(R1,2)
      RR2=HA(R1,3)
      IF(RR2.LT.RR1)   GO TO 1080
      DO 1070 J=RR1,RR2
      R2=SNR(J)
 1070 B(R1)=B(R1)-A(J)*B(R2)
 1080 CONTINUE
 1090 B(R1)=B(R1)/PIVOT(R1)
C
C IF INTERCHANGES WERE USED DURING THE  ELIMINATION THEN A REORDERING IN
C THE SOLUTION VECTOR IS MADE.
C
      IF(IPIV.EQ.0)GO TO 1110
      DO 1100 I=1,N7
      R1=N-I
      R2=HA(R1,8)
      T=B(R2)
      B(R2)=B(R1)
 1100 B(R1)=T
 1110 RETURN
      END
