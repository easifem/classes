!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a Gmsh physical group to a file unit
!
! Display writes the message, then indx, name, dim and tags.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GmshPhysicalGroup_Class, ONLY: GmshPhysicalGroup_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(GmshPhysicalGroup_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(dim=2, tags=[1, 2], name="domain", indx=3)

! Test 1: the first line is the message, the others hold the data
BLOCK
  INTEGER(I4B) :: unitno, ios
  CHARACTER(256) :: line, iomsg
  CHARACTER(2048) :: alltext
  OPEN (newunit=unitno, status="SCRATCH", action="READWRITE")
  CALL obj%Display(msg="group:", unitno=unitno)
  REWIND (unitno)
  READ (unitno, "(A)") line
  CALL OK(INDEX(line, "group:") .GT. 0, "first line is msg")
  alltext = ""
  readloop: DO
    READ (unitno, "(A)", iostat=ios, iomsg=iomsg) line
    IF (ios .NE. 0) EXIT readloop
    alltext = TRIM(alltext)//" "//TRIM(ADJUSTL(line))
  END DO readloop
  CALL OK(INDEX(alltext, "indx:") .GT. 0, "indx is written")
  CALL OK(INDEX(alltext, "domain") .GT. 0, "name is written")
  CALL OK(INDEX(alltext, "dim:") .GT. 0, "dim is written")
  CALL OK(INDEX(alltext, "tags:") .GT. 0, "tags are written")
  CLOSE (unitno)
END BLOCK

END PROGRAM main
