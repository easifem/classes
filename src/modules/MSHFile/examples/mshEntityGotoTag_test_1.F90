!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Find the $Entities section of a msh file
!
! GotoTag moves the file to the line after "$Entities". The next
! line holds the number of point, curve, surface and volume
! entities. The file must be open with read access. GotoTag sets
! error to 0 when it finds the tag.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshEntity_Class, ONLY: mshEntity_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/mshEntity_data_1.msh"
TYPE(mshEntity_) :: obj
TYPE(TxtFile_) :: mshfile

CALL e%SetQuietMode(math%yes)

CALL mshfile%Initiate(filename=filename, status="OLD", action="READ")
CALL mshfile%OPEN()

! Test 1: GotoTag finds $Entities
BLOCK
  INTEGER(I4B) :: error

  error = 1
  CALL obj%GotoTag(mshFile=mshfile, error=error)
  CALL OK(error .EQ. 0, "GotoTag: error is zero")
END BLOCK

! Test 2: the next line holds the number of entities
BLOCK
  INTEGER(I4B) :: tp, tc, ts, tv

  READ (mshfile%GetUnitNo(), *) tp, tc, ts, tv
  CALL OK(tp .EQ. 2, "GotoTag: two point entities")
  CALL OK(tc .EQ. 1, "GotoTag: one curve entity")
  CALL OK(ts .EQ. 1, "GotoTag: one surface entity")
  CALL OK(tv .EQ. 1, "GotoTag: one volume entity")
END BLOCK

CALL mshfile%DEALLOCATE()
CALL obj%DEALLOCATE()

END PROGRAM main
