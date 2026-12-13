!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a Gmsh line to a file unit
!
! Display writes the message, then pointId and indx.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshLine_Class, ONLY: GmshLine_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshLine_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(pointId=[1, 2], indx=4)

! Test 1: the first line is the message, the others hold the data
BLOCK
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg
  CHARACTER(2048) :: alltext
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display(msg="line:", unitno=unitno)
  REWIND (unitno)
  READ (unitno, "(A)") line
  CALL OK(INDEX(line, "line:") .GT. 0, "first line is msg")
  alltext = ""
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    alltext = TRIM(alltext)//" "//TRIM(ADJUSTL(line))
  END DO readloop
  CALL OK(INDEX(alltext, "pointId:") .GT. 0, "pointId is written")
  CALL OK(INDEX(alltext, "indx:") .GT. 0, "indx is written")
  CLOSE (unitno)
END BLOCK

END PROGRAM main
