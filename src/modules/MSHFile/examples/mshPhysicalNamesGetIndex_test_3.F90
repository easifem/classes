!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: getIndex returns the first of several matching groups
!
! The groups 2 and 3 of the file have the same dimension 2 and tag 4.
! getIndex with `dim` and `tag` returns the first one.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshPhysicalNames_Class, ONLY: mshPhysicalNames_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: fname = &
                           "./meshdata/physical_names_repeated.msh"
TYPE(mshPhysicalNames_) :: obj
TYPE(TxtFile_) :: mshFile
INTEGER(I4B) :: error, indx(2)

CALL e%SetQuietMode(math%yes)

CALL mshFile%Initiate(filename=fname, status="OLD", action="READ")
CALL mshFile%OPEN()
error = 0
CALL obj%READ(mshFile=mshFile, error=error)
CALL mshFile%DEALLOCATE()
CALL OK(error .EQ. 0, "Read: no error")

! Test 1: one tag
CALL OK(obj%getIndex(dim=2, tag=4) .EQ. 2, &
        "getIndex(dim, tag): first match")

! Test 2: several tags
indx = obj%getIndex(dim=2, tag=[5, 4])
CALL OK(ALL(indx .EQ. [4, 2]), "getIndex(dim, tags): first match")

CALL obj%DEALLOCATE()

END PROGRAM main
