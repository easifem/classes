!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Display skips the arrays that are not allocated
!
! The entities of this file have no physical tags and no bounding
! entities, like a closed curve. Display prints their bounding box and
! skips the missing arrays. It also skips the node coordinates and the
! connectivity when only the node and element numbers are set.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE mshEntity_Class, ONLY: mshEntity_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
                           "./meshdata/mshEntity_no_bounding.msh"
CHARACTER(*), PARAMETER :: outname = "./mshEntityDisplay_test_2_out.txt"
TYPE(mshEntity_) :: curve, surface, volume
TYPE(TxtFile_) :: mshfile, outfile, infile
TYPE(String), ALLOCATABLE :: lines(:)
INTEGER(I4B) :: error, tp, tc, ts, tv

CALL e%SetQuietMode(math%yes)

CALL mshfile%Initiate(filename=filename, status="OLD", action="READ")
CALL mshfile%OPEN()
CALL curve%GotoTag(mshFile=mshfile, error=error)
READ (mshfile%GetUnitNo(), *) tp, tc, ts, tv
CALL curve%READ(mshFile=mshfile, dim=1, readTag=.FALSE., error=error)
CALL surface%READ(mshFile=mshfile, dim=2, readTag=.FALSE., &
                  error=error)
CALL volume%READ(mshFile=mshfile, dim=3, readTag=.FALSE., error=error)
CALL mshfile%DEALLOCATE()

! Only the numbers are set, not the coordinates and the connectivity
CALL curve%SetIntNodeNumber([1_I4B, 2_I4B])
CALL curve%SetElemNumber([5_I4B])

CALL outfile%Initiate(filename=outname, status="REPLACE", &
                      action="WRITE")
CALL outfile%OPEN()
CALL curve%Display(msg="curve entity", unitNo=outfile%GetUnitNo())
CALL surface%Display(msg="surface entity", unitNo=outfile%GetUnitNo())
CALL volume%Display(msg="volume entity", unitNo=outfile%GetUnitNo())
CALL outfile%DEALLOCATE()

CALL infile%Initiate(filename=outname, status="OLD", action="READ")
CALL infile%OPEN()
CALL infile%ReadLines(val=lines)

! Test 1: Display prints all three entities
BLOCK
  CALL OK(HasLine(lines, "curve entity"), "Display: curve")
  CALL OK(HasLine(lines, "surface entity"), "Display: surface")
  CALL OK(HasLine(lines, "volume entity"), "Display: volume")
  CALL OK(HasLine(lines, "maxZ"), "Display: bounding box")
END BLOCK

! Test 2: Display skips the bounding entities
BLOCK
  CALL OK(.NOT. HasLine(lines, "Bounding"), &
          "Display: no bounding entities")
END BLOCK

! Test 3: Display prints the numbers and skips the missing arrays
BLOCK
  CALL OK(HasLine(lines, "Internal Node Number"), &
          "Display: node numbers")
  CALL OK(HasLine(lines, "Element number"), "Display: element numbers")
  CALL OK(.NOT. HasLine(lines, "Nodal Coordinates"), &
          "Display: no node coordinates")
  CALL OK(.NOT. HasLine(lines, "Connectivity"), &
          "Display: no connectivity")
END BLOCK

CALL infile%DEALLOCATE(delete=math%yes)
CALL curve%DEALLOCATE()
CALL surface%DEALLOCATE()
CALL volume%DEALLOCATE()

CONTAINS

! Returns true if a line of alines contains text
FUNCTION HasLine(alines, text) RESULT(ans)
  TYPE(String), INTENT(IN) :: alines(:)
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: ii

  ans = .FALSE.
  DO ii = 1, SIZE(alines)
    ans = INDEX(alines(ii)%chars(), text) .GT. 0
    IF (ans) RETURN
  END DO
END FUNCTION HasLine

END PROGRAM main
