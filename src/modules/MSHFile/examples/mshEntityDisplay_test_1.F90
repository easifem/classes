!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display the content of point and volume entities
!
! Display writes the message, the tag, the type of entity and its
! data to unitNo (default: the screen). The generic Display(obj,
! msg, unitNo) does the same as obj%Display(msg, unitNo). This test
! writes to a file and checks a few lines.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE mshEntity_Class, ONLY: Display
USE mshEntity_Class, ONLY: mshEntity_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
USE TxtFile_Class, ONLY: TxtFile_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/mshEntity_data_1.msh"
CHARACTER(*), PARAMETER :: outname = "./Display_test_1_out.txt"
TYPE(mshEntity_) :: point, curve, surface, volume
TYPE(TxtFile_) :: mshfile, outfile, infile
TYPE(String), ALLOCATABLE :: lines(:)
INTEGER(I4B) :: error, tp, tc, ts, tv

CALL e%SetQuietMode(math%yes)

CALL mshfile%Initiate(filename=filename, status="OLD", action="READ")
CALL mshfile%OPEN()
CALL point%GotoTag(mshFile=mshfile, error=error)
READ (mshfile%GetUnitNo(), *) tp, tc, ts, tv
CALL point%READ(mshFile=mshfile, dim=0, readTag=.FALSE., error=error)
CALL point%READ(mshFile=mshfile, dim=0, readTag=.FALSE., error=error)
CALL curve%READ(mshFile=mshfile, dim=1, readTag=.FALSE., error=error)
CALL surface%READ(mshFile=mshfile, dim=2, readTag=.FALSE., &
                  error=error)
CALL volume%READ(mshFile=mshfile, dim=3, readTag=.FALSE., error=error)
CALL mshfile%DEALLOCATE()

! point now holds the second point entity, uid 2
CALL outfile%Initiate(filename=outname, status="REPLACE", &
                      action="WRITE")
CALL outfile%OPEN()
CALL point%Display(msg="point entity", unitNo=outfile%GetUnitNo())
CALL curve%Display(msg="curve entity", unitNo=outfile%GetUnitNo())
CALL surface%Display(msg="surface entity", unitNo=outfile%GetUnitNo())
CALL Display(volume, msg="volume entity", unitNo=outfile%GetUnitNo())
CALL outfile%DEALLOCATE()

CALL infile%Initiate(filename=outname, status="OLD", action="READ")
CALL infile%OPEN()
CALL infile%ReadLines(val=lines)

! Test 1: the message is the first line
BLOCK
  CALL OK(lines(1)%chars() .EQ. "point entity", &
          "Display: message is the first line")
END BLOCK

! Test 2: each entity shows its type
BLOCK
  CALL OK(HasLine(lines, "Type: Point"), "Display: Type: Point")
  CALL OK(HasLine(lines, "Type: Curve"), "Display: Type: Curve")
  CALL OK(HasLine(lines, "Type: Surface"), "Display: Type: Surface")
  CALL OK(HasLine(lines, "Type: Volume"), "Display: Type: Volume")
END BLOCK

! Test 3: the generic Display writes the volume message
BLOCK
  CALL OK(HasLine(lines, "volume entity"), &
          "Display (generic): volume message")
END BLOCK

CALL infile%DEALLOCATE(delete=math%yes)
CALL point%DEALLOCATE()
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
    IF (INDEX(alines(ii)%chars(), text) .GT. 0) THEN
      ans = .TRUE.
      RETURN
    END IF
  END DO
END FUNCTION HasLine

END PROGRAM main
