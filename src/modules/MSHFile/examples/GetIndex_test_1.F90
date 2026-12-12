!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Find an entity by its tag in an array of entities
!
! GetIndex returns the position of the first entity whose uid
! equals the given tag. It returns 0 when no entity has the tag.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE mshEntity_Class, ONLY: GetIndex
USE mshEntity_Class, ONLY: mshEntity_
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/mshEntity_data_1.msh"
TYPE(mshEntity_) :: points(2)
TYPE(TxtFile_) :: mshfile
INTEGER(I4B) :: error, tp, tc, ts, tv

CALL e%SetQuietMode(math%yes)

! read the two point entities, with tags 1 and 2
CALL mshfile%Initiate(filename=filename, status="OLD", action="READ")
CALL mshfile%OPEN()
CALL points(1)%GotoTag(mshFile=mshfile, error=error)
READ (mshfile%GetUnitNo(), *) tp, tc, ts, tv
CALL points(1)%READ(mshFile=mshfile, dim=0, readTag=.FALSE., &
                    error=error)
CALL points(2)%READ(mshFile=mshfile, dim=0, readTag=.FALSE., &
                    error=error)
CALL mshfile%DEALLOCATE()

! Test 1: tags that exist
BLOCK
  CALL OK(GetIndex(points, 1) .EQ. 1, "GetIndex: tag 1 is at 1")
  CALL OK(GetIndex(points, 2) .EQ. 2, "GetIndex: tag 2 is at 2")
END BLOCK

! Test 2: a tag that does not exist gives 0
BLOCK
  CALL OK(GetIndex(points, 99) .EQ. 0, "GetIndex: missing tag is 0")
END BLOCK

! Test 3: an empty array gives 0
BLOCK
  CALL OK(GetIndex(points(1:0), 1) .EQ. 0, "GetIndex: empty array")
END BLOCK

CALL points(1)%DEALLOCATE()
CALL points(2)%DEALLOCATE()

END PROGRAM main
