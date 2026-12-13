!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Display a material model
!
! AbstractMaterialModel_ is abstract. The helper module below defines
! MockModel_, a concrete child that stores one real value. The output
! of AbstractMaterialModelDisplay goes to a file, which the test reads
! back.
!
! The tests check that:
!
! - an object that is not initiated prints msg and isInit, but no name,
! - an initiated object also prints its name,
! - after a shorter name replaces a longer one, only the new name is
!   printed.

MODULE Display_test_1_Helper
USE AbstractMaterialModel_Class, ONLY: AbstractMaterialModel_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE tomlf, ONLY: toml_table
IMPLICIT NONE
PRIVATE

PUBLIC :: MockModel_

TYPE, EXTENDS(AbstractMaterialModel_) :: MockModel_
  REAL(DFP) :: val = 0.0_DFP
CONTAINS
  PROCEDURE, PASS(obj) :: ImportFromToml1 => mock_ImportFromToml1
  PROCEDURE, PASS(obj) :: GetDataSize => mock_GetDataSize
  PROCEDURE, PASS(obj) :: GetData => mock_GetData
  PROCEDURE, PASS(obj) :: SetData => mock_SetData
  PROCEDURE, PASS(obj) :: UpdateData => mock_UpdateData
END TYPE MockModel_

CONTAINS

SUBROUTINE mock_ImportFromToml1(obj, table)
  CLASS(MockModel_), INTENT(INOUT) :: obj
  TYPE(toml_table), INTENT(INOUT) :: table
END SUBROUTINE mock_ImportFromToml1

FUNCTION mock_GetDataSize(obj) RESULT(ans)
  CLASS(MockModel_), INTENT(IN) :: obj
  INTEGER(I4B) :: ans
  ans = 1
END FUNCTION mock_GetDataSize

SUBROUTINE mock_GetData(obj, DATA, tsize)
  CLASS(MockModel_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(INOUT) :: DATA(:)
  INTEGER(I4B), INTENT(OUT) :: tsize
  tsize = 1
  DATA(1) = obj%val
END SUBROUTINE mock_GetData

SUBROUTINE mock_SetData(obj, DATA)
  CLASS(MockModel_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(IN) :: DATA(:)
  obj%val = DATA(1)
END SUBROUTINE mock_SetData

SUBROUTINE mock_UpdateData(obj, DATA, tsize)
  CLASS(MockModel_), INTENT(INOUT) :: obj
  REAL(DFP), INTENT(INOUT) :: DATA(:)
  INTEGER(I4B), INTENT(OUT) :: tsize
  tsize = 1
  DATA(1) = obj%val
END SUBROUTINE mock_UpdateData

END MODULE Display_test_1_Helper

PROGRAM main
USE AbstractMaterialModel_Class, ONLY: AbstractMaterialModelDisplay
USE BaseType, ONLY: math => TypeMathOpt
USE Display_test_1_Helper, ONLY: MockModel_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: outFile = "Display_test_1.txt"
TYPE(MockModel_) :: obj
INTEGER(I4B) :: unitNo

CALL e%SetQuietMode(math%yes)

! Test 1: not initiated, msg and isInit only
BLOCK
  CALL obj%SetName("water")
  OPEN (newunit=unitNo, file=outFile, status="replace", action="write")
  CALL AbstractMaterialModelDisplay(obj=obj, msg="model", unitNo=unitNo)
  CLOSE (unitNo)
  CALL OK(CountLines(outFile, "model") .EQ. 1 .AND. &
          CountLines(outFile, "isInit") .EQ. 1, &
          "not initiated: msg and isInit")
  CALL OK(CountLines(outFile, "name") .EQ. 0, "not initiated: no name")
END BLOCK

! Test 2: initiated, the name is printed
BLOCK
  CALL obj%SetIsInitiated(math%yes)
  OPEN (newunit=unitNo, file=outFile, status="replace", action="write")
  CALL obj%Display(msg="model", unitNo=unitNo)
  CLOSE (unitNo)
  CALL OK(CountLines(outFile, "water") .EQ. 1, "initiated: name printed")
END BLOCK

! Test 3: a shorter name replaces a longer one in the output
BLOCK
  CALL obj%SetName("xy")
  OPEN (newunit=unitNo, file=outFile, status="replace", action="write")
  CALL obj%Display(msg="model", unitNo=unitNo)
  CLOSE (unitNo)
  CALL OK(CountLines(outFile, "xy") .EQ. 1 .AND. &
          CountLines(outFile, "xyter") .EQ. 0, "only the new name printed")
END BLOCK

CALL obj%DEALLOCATE()

! Remove the output file
OPEN (newunit=unitNo, file=outFile, status="old", action="readwrite")
CLOSE (unitNo, status="delete")

CONTAINS

!----------------------------------------------------------------------------
!                                                                 CountLines
!----------------------------------------------------------------------------

! Number of lines of the file that contain substr
FUNCTION CountLines(filename, substr) RESULT(ans)
  CHARACTER(*), INTENT(IN) :: filename, substr
  INTEGER(I4B) :: ans

  CHARACTER(256) :: line, iomsg
  INTEGER(I4B) :: iunit, iostat

  ans = 0
  OPEN (newunit=iunit, file=filename, status="old", action="read")
  readLines: DO
    READ (iunit, "(A)", iostat=iostat, iomsg=iomsg) line
    IF (iostat .NE. 0) EXIT readLines
    IF (INDEX(line, substr) .GT. 0) ans = ans + 1
  END DO readLines
  CLOSE (iunit)
END FUNCTION CountLines

END PROGRAM main
