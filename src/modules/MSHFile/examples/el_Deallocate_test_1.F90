!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Reset a mshElements_ object to its default state
!
! Deallocate sets the number of entity blocks, the number of
! elements and the element tag range to zero. Both the type-bound
! call and the generic `DEALLOCATE` do this.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE mshElements_Class, ONLY: DEALLOCATE
USE mshElements_Class, ONLY: mshElements_
USE mshFormat_Class, ONLY: mshFormat_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/two_tri3_sparse.msh"
TYPE(mshElements_) :: obj
TYPE(mshFormat_) :: fmt
TYPE(TxtFile_) :: mshFile

CALL e%SetQuietMode(math%yes)

CALL mshFile%Initiate(filename=filename, status="OLD", action="READ")
CALL mshFile%OPEN()

! Test 1: type-bound Deallocate after Read
BLOCK
  INTEGER(I4B) :: error

  error = 0
  CALL obj%READ(mshFile=mshFile, mshFormat=fmt, error=error)
  CALL obj%DEALLOCATE()

  CALL OK(IsDefault(obj), "Deallocate: all values are zero")
END BLOCK

! Test 2: generic DEALLOCATE after Read
BLOCK
  INTEGER(I4B) :: error

  error = 0
  CALL obj%READ(mshFile=mshFile, mshFormat=fmt, error=error)
  CALL DEALLOCATE(obj)

  CALL OK(IsDefault(obj), "DEALLOCATE (generic): all values are zero")
END BLOCK

CALL mshFile%DEALLOCATE()

CONTAINS

FUNCTION IsDefault(el) RESULT(ans)
  TYPE(mshElements_), INTENT(IN) :: el
  LOGICAL(LGT) :: ans
  ans = el%GetNumEntityBlocks() .EQ. 0 &
        .AND. el%GetNumElements() .EQ. 0 &
        .AND. el%GetMinElementTag() .EQ. 0 &
        .AND. el%GetMaxElementTag() .EQ. 0
END FUNCTION IsDefault

END PROGRAM main
