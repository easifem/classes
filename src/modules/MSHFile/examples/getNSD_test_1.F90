!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the dimension of every physical group
!
! getNSD returns the spatial dimension of each physical group, in file
! order: 0 point, 1 curve, 2 surface, 3 volume.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshPhysicalNames_Class, ONLY: mshPhysicalNames_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

TYPE(mshPhysicalNames_) :: obj
TYPE(TxtFile_) :: mshFile
INTEGER(I4B) :: error

CALL e%SetQuietMode(math%yes)

CALL mshFile%Initiate(filename="./meshdata/physical_names.msh", &
                      status="OLD", action="READ")
CALL mshFile%OPEN()
CALL obj%READ(mshFile=mshFile, error=error)
CALL mshFile%DEALLOCATE()

! Test 1: dimensions of all groups
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nsd(:)
  nsd = obj%getNSD()
  CALL OK(SIZE(nsd) .EQ. 6, "getNSD: size")
  CALL OK(ALL(nsd .EQ. [0, 1, 1, 2, 2, 3]), "getNSD: values")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
