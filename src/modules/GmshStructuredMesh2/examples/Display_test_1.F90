!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display an initiated structured grid to a file unit
!
! Display writes the message, the input data and the derived edges and
! curve loops. Call it after Initiate: the arrays must be allocated.
!
! Needs easifemClasses built with the Gmsh SDK (USE_GMSH_SDK).

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GmshStructuredMesh2_Class, ONLY: GmshStructuredMesh2_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshStructuredMesh2_) :: obj
REAL(DFP) :: p1(3, 2), p2(3, 2)
INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)

p1 = 0.0_DFP
p1(1, 2) = 1.0_DFP
p2 = 0.0_DFP
p2(2, 2) = 1.0_DFP

CALL obj%Initiate(filename="Display_test_1.msh", &
                  pointsOnAxis1=p1, transfinitePointsOnAxis1=[3], &
                  pointsOnAxis2=p2, transfinitePointsOnAxis2=[3])

OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE")
CALL obj%Display(msg="my structured mesh", unitNo=unitNo)
REWIND (unitNo)

! Test 1: the output has the message and the total surfaces
BLOCK
  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: iostat, nlines
  LOGICAL :: hasMsg, hasSurf
  hasMsg = .FALSE.
  hasSurf = .FALSE.
  nlines = 0
  readLines: DO
    READ (unitNo, "(A)", iostat=iostat, iomsg=iomsg) line
    IF (iostat .NE. 0) EXIT readLines
    nlines = nlines + 1
    hasMsg = hasMsg .OR. (INDEX(line, "my structured mesh") .GT. 0)
    hasSurf = hasSurf .OR. (INDEX(line, "Total surfaces") .GT. 0)
  END DO readLines
  CALL OK(nlines .GT. 0, "Display writes lines")
  CALL OK(hasMsg, "the message is written")
  CALL OK(hasSurf, "Total surfaces is written")
END BLOCK

CLOSE (unitNo)
CALL obj%DEALLOCATE()
END PROGRAM main
