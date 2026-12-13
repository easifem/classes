!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Display method of Tree3R class

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
USE Tree3R_Class, ONLY: Tree3R_
IMPLICIT NONE

TYPE(Tree3R_), TARGET :: lastLeft, lastRight
TYPE(Tree3R_) :: obj
REAL(DFP) :: leftCoeff(0:0), rightCoeff(0:0)

CALL e%SetQuietMode(math%yes)

leftCoeff = 2.0_DFP
rightCoeff = 3.0_DFP
CALL obj%Initiate(n=1, leftCoeff=leftCoeff, rightCoeff=rightCoeff, &
                  lastLeft=lastLeft, lastRight=lastRight)

! Test 1: Display on the screen
CALL obj%Display(msg="Tree3R:")

! Test 2: Display writes the node and both leaves
BLOCK
  INTEGER(I4B) :: unitno, ios, nmsg, nleft, nright
  CHARACTER(256) :: line, iomsg

  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE", &
        form="FORMATTED")
  CALL obj%Display(msg="my tree", unitno=unitno)
  REWIND (unitno)

  nmsg = 0
  nleft = 0
  nright = 0
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    IF (INDEX(line, "my tree") .GT. 0) nmsg = nmsg + 1
    IF (INDEX(line, "left=") .GT. 0) nleft = nleft + 1
    IF (INDEX(line, "right=") .GT. 0) nright = nright + 1
  END DO readloop
  CLOSE (unitno)

  CALL OK(nmsg .EQ. 1, "Display: message")
  CALL OK(nleft .EQ. 1, "Display: left leaf")
  CALL OK(nright .EQ. 1, "Display: right leaf")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
