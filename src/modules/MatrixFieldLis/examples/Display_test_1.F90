!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Display a LIS matrix field
!
! The LIS matrix field obj is initiated from the LIS scalar field u
! (order 1 Lagrange on square_3x2.h5, six DOFs).
!
! Display writes the content of the MatrixField_ part and then the
! zero-based arrays lis_ia and lis_ja. Here it writes to a scratch file.
! The test reads the file back and looks for the lines of lis_ia and
! lis_ja.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LisOmpEngine_Class, ONLY: LisOmpEngine_
USE MatrixFieldLis_Class, ONLY: MatrixFieldLis_
USE ScalarFieldLis_Class, ONLY: ScalarFieldLis_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "MatrixFieldLis_test.toml"
TYPE(LisOmpEngine_) :: lis
TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(ScalarFieldLis_) :: u
TYPE(MatrixFieldLis_) :: obj

CALL e%SetQuietMode(math%yes)
CALL lis%Initiate()
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(fedof=fedof, geofedof=geofedof, dom=dom, &
                      filename=tomlFileName, tomlName="u")
CALL obj%Initiate(obj2=u)

! Test 1: Display writes the message, lis_ia and lis_ja to a unit
BLOCK
  INTEGER(I4B) :: unitNo

  OPEN (newunit=unitNo, status="SCRATCH", action="READWRITE", &
        form="FORMATTED")
  CALL obj%Display(msg="MatrixFieldLis obj", unitNo=unitNo)
  REWIND (unitNo)
  CALL OK(HasText(unitNo, "MatrixFieldLis obj"), "Display: message")
  REWIND (unitNo)
  CALL OK(HasText(unitNo, "lis_ia:"), "Display: lis_ia")
  REWIND (unitNo)
  CALL OK(HasText(unitNo, "lis_ja:"), "Display: lis_ja")
  CLOSE (unitNo)
END BLOCK

! Test 2: Display on stdout
BLOCK
  CALL obj%Display(msg="MatrixFieldLis obj on stdout")
  CALL OK(.TRUE., "Display: stdout")
END BLOCK

CALL obj%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL lis%DEALLOCATE()

CONTAINS

! True if a line of the file on unitNo contains text
FUNCTION HasText(unitNo, text) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: unitNo
  CHARACTER(*), INTENT(IN) :: text
  LOGICAL(LGT) :: ans

  CHARACTER(1024) :: line
  CHARACTER(256) :: msg
  INTEGER(I4B) :: ios

  ans = .FALSE.
  readLines: DO
    READ (unitNo, "(A)", iostat=ios, iomsg=msg) line
    IF (ios .NE. 0) EXIT readLines
    IF (INDEX(line, text) .GT. 0) THEN
      ans = .TRUE.
      EXIT readLines
    END IF
  END DO readLines
END FUNCTION HasText

END PROGRAM main
