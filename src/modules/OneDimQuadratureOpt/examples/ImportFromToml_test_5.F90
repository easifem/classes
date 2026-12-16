!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Type name, shape of refelemCoord and printToml in the toml import
!
! The key `refelemCoord` needs one row with two values. A debug build
! raises an error for another shape. SetStopOnError(.FALSE.) lets the
! program go on, so the test can check the end points.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE OneDimQuadratureOpt_Class, ONLY: OneDimQuadratureOpt_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: set_value
USE tomlf, ONLY: toml_table
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(OneDimQuadratureOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the type name is stored in upper case, as Initiate does
BLOCK
  TYPE(toml_table) :: table
  CALL set_value(table, "quadratureType", "GaussLegendre")
  CALL set_value(table, "order", 3_I4B)
  CALL obj%ImportFromToml(table=table)
  CALL OK(IsDisplayed(obj, "GAUSSLEGENDRE"), "type name is upper case")
END BLOCK

! Test 2: a scalar refelemCoord leaves no undefined end point
BLOCK
  TYPE(toml_table) :: table
  REAL(DFP) :: coord(1, 2)
  CALL set_value(table, "order", 3_I4B)
  CALL set_value(table, "refelemCoord", 0.5_DFP)
  CALL e%SetStopOnError(math%no)
  CALL obj%ImportFromToml(table=table)
  CALL e%SetStopOnError(math%yes)
  CALL obj%GetParam(refelemCoord=coord)
  CALL OK(ABS(coord(1, 1) - 0.5_DFP) .LT. tol, "first end is 0.5")
  CALL OK(ABS(coord(1, 2) - 1.0_DFP) .LT. tol, "second end is default 1")
END BLOCK

! Test 3: printToml prints the table, the import is the same
BLOCK
  REAL(DFP) :: coord(1, 2)
  CALL obj%ImportFromToml(tomlName="quadOpt", printToml=math%yes, &
                          filename="ImportFromToml_test_2.toml")
  CALL obj%GetParam(refelemCoord=coord)
  CALL OK(obj%GetQuadratureOrder() .EQ. 3_I4B, "printToml: order is 3")
  CALL OK(ABS(coord(1, 1)) .LT. tol .AND. &
          ABS(coord(1, 2) - 2.0_DFP) .LT. tol, "printToml: coord is [0,2]")
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Return true if the output of Display contains key.
FUNCTION IsDisplayed(obj, key) RESULT(ans)
  TYPE(OneDimQuadratureOpt_), INTENT(IN) :: obj
  !! the object to display
  CHARACTER(*), INTENT(IN) :: key
  !! text to look for
  LOGICAL :: ans
  !! true if a line contains key
  CHARACTER(1024) :: aline
  CHARACTER(256) :: iomsg
  INTEGER(I4B) :: unitNo, iostat

  ans = .FALSE.
  OPEN (NEWUNIT=unitNo, STATUS="SCRATCH", ACTION="READWRITE")
  CALL obj%Display(msg="quadrature:", unitNo=unitNo)
  REWIND (unitNo)
  readLoop: DO
    READ (unitNo, "(A)", IOSTAT=iostat, IOMSG=iomsg) aline
    IF (iostat .NE. 0) EXIT readLoop
    ans = INDEX(aline, key) .GT. 0
    IF (ans) EXIT readLoop
  END DO readLoop
  CLOSE (unitNo)
END FUNCTION IsDisplayed

END PROGRAM main
