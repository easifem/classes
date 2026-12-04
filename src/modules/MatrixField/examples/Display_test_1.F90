!> author: Vikas Sharma, Ph. D.
! date: 2026-12-04
! summary: Display a matrix field
!
! Display(msg, unitNo) writes the content of a matrix field to unitNo.
! Here unitNo is a scratch file. The test reads the file back and looks
! for the message and for the lines of the matrix field data.
!
! The generic MatrixFieldDisplay(obj, msg, unitNo) does the same.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE MatrixField_Class, ONLY: MatrixField_
USE MatrixField_Class, ONLY: MatrixFieldDisplay
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixField_test.toml"
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarField_) :: u
TYPE(MatrixField_) :: obj
INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL obj%Initiate(obj2=u)

OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE", &
      FORM="FORMATTED")

! Test 1: Display writes the message and the matrix field data
BLOCK
  CALL obj%Display(msg="MatrixField K", unitNo=unitNo)
  REWIND (unitNo)
  CALL OK(HasLine(unitNo, "MatrixField K"), "Display: message")
  REWIND (unitNo)
  CALL OK(HasLine(unitNo, "Is Rectangle"), "Display: isRectangle")
  REWIND (unitNo)
  CALL OK(HasLine(unitNo, "CSRMatrix_::mat"), "Display: mat")
  REWIND (unitNo)
  CALL OK(.NOT. HasLine(unitNo, "CSRMatrix_::submat"), &
          "Display: no submat before ApplyDirichletBC")
END BLOCK

! Test 2: the generic MatrixFieldDisplay
BLOCK
  REWIND (unitNo)
  ENDFILE (unitNo)
  REWIND (unitNo)
  CALL MatrixFieldDisplay(obj=obj, msg="Generic display", unitNo=unitNo)
  REWIND (unitNo)
  CALL OK(HasLine(unitNo, "Generic display"), "MatrixFieldDisplay: message")
  REWIND (unitNo)
  CALL OK(HasLine(unitNo, "CSRMatrix_::mat"), "MatrixFieldDisplay: mat")
END BLOCK

CLOSE (unitNo)
CALL obj%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! True if a line of the file unitNo contains text
FUNCTION HasLine(unitNo, text) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitNo
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL(LGT) :: ans

  CHARACTER(512) :: line
  INTEGER(I4B) :: ios

  ans = .FALSE.
  DO
    READ (unitNo, "(A)", IOSTAT=ios) line
    IF (ios .NE. 0) EXIT
    IF (INDEX(line, text) .GT. 0) THEN
      ans = .TRUE.
      EXIT
    END IF
  END DO
END FUNCTION HasLine

END PROGRAM main
