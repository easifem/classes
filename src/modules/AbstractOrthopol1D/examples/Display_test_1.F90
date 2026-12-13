!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the recurrence of every node of the tree
!
! Display writes the text of GetStringToDisplay for the node and then
! for each node down the Jn_1 chain, so P_n, P_{n-1}, ..., P_0 appear.
! The test writes to a file and reads the text back.
!
! AbstractOrthopol1D_ is abstract, so the test uses the child Jacobi1D_.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 2
TYPE(Jacobi1D_) :: obj
REAL(DFP) :: cf(0:n - 1, 2), sc(0:n - 1, 2)

CALL e%SetQuietMode(math%yes)

cf(:, 1) = 0.0_DFP
cf(0, 2) = 2.0_DFP
cf(1, 2) = 1.0_DFP / 3.0_DFP
sc = 1.0_DFP

CALL obj%Initiate(varname="x", n=n, coeff=cf, scale=sc)

! Test 1: the output names P_2, P_1 and P_0
BLOCK
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg
  LOGICAL :: found2, found1, found0

  OPEN (newunit=unitno, file="Display_test_1.txt", status="REPLACE", &
        action="READWRITE")
  CALL obj%Display(msg="Legendre:", unitno=unitno)
  REWIND (unitno)

  found2 = .FALSE.
  found1 = .FALSE.
  found0 = .FALSE.
  readLoop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readLoop
    IF (INDEX(line, "P_2( x ) =") .GT. 0) found2 = .TRUE.
    IF (INDEX(line, "P_1( x ) =") .GT. 0) found1 = .TRUE.
    IF (INDEX(line, "P_0( x ) = 1") .GT. 0) found0 = .TRUE.
  END DO readLoop
  CLOSE (unitno, status="DELETE")

  CALL OK(found2, "Display writes P_2")
  CALL OK(found1, "Display writes P_1")
  CALL OK(found0, "Display writes P_0")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
