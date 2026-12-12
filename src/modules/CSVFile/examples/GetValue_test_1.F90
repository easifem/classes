!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Get one cell of a CSV file as integer, real, logical or text
!
! GetValue converts the cell (irow, icol) to the type of `val`.
! The file `CSVFile_data_2.csv` has the columns id, x, flag and name.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE CSVFile_Class, ONLY: CSVFile_
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: DFP
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: LGT
  USE String_Class, ONLY: String
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "./CSVFile_data_2.csv"
  TYPE(CSVFile_) :: obj

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, action="READ", status="OLD", &
                    comment="#")
  CALL obj%SetHeaderIndx(2)
  CALL obj%OPEN()
  CALL obj%READ()

  ! Test 1: integer cell
  BLOCK
    INTEGER(I4B) :: ival
    CALL obj%GetValue(irow=2, icol=1, val=ival)
    CALL OK(ival .EQ. 2, "GetValue: integer")
  END BLOCK

  ! Test 2: real cell
  BLOCK
    REAL(DFP) :: rval
    CALL obj%GetValue(irow=3, icol=2, val=rval)
    CALL OK(ABS(rval + 3.0_DFP) .LT. 1.0E-10_DFP, "GetValue: real")
  END BLOCK

  ! Test 3: logical cells
  BLOCK
    LOGICAL(LGT) :: lval
    CALL obj%GetValue(irow=1, icol=3, val=lval)
    CALL OK(lval, "GetValue: logical T")
    CALL obj%GetValue(irow=2, icol=3, val=lval)
    CALL OK(.NOT. lval, "GetValue: logical F")
  END BLOCK

  ! Test 4: character cell
  BLOCK
    CHARACTER(16) :: cval
    CALL obj%GetValue(irow=2, icol=4, val=cval)
    CALL OK(TRIM(cval) .EQ. "beta", "GetValue: character")
  END BLOCK

  ! Test 5: String cell
  BLOCK
    TYPE(String) :: sval
    CALL obj%GetValue(irow=1, icol=4, val=sval)
    CALL OK(sval%chars() .EQ. "alpha", "GetValue: String")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
