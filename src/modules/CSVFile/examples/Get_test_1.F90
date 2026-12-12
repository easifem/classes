!> author: Vikas Sharma, Ph. D.
! date: 2026-12-12
! summary: Get a whole column of a CSV file
!
! The generic Get with `icol` and an allocatable `val` returns a
! column. `val` is reallocated to the number of rows. GetColumn
! fills an array that the caller has already allocated.
! The file `CSVFile_data_2.csv` has the columns id, x, flag and name.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE BaseType, ONLY: IntVector_
  USE BaseType, ONLY: RealVector_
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
  REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
  TYPE(CSVFile_) :: obj

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL obj%Initiate(filename=filename, action="READ", status="OLD", &
                    comment="#")
  CALL obj%SetHeaderIndx(2)
  CALL obj%OPEN()
  CALL obj%READ()

  ! Test 1: integer column
  BLOCK
    INTEGER(I4B), ALLOCATABLE :: ivec(:)
    CALL obj%Get(icol=1, val=ivec)
    CALL OK(SIZE(ivec) .EQ. 3, "Get integer: size")
    CALL OK(ALL(ivec .EQ. [1, 2, 3]), "Get integer: values")
  END BLOCK

  ! Test 2: real column
  BLOCK
    REAL(DFP), ALLOCATABLE :: rvec(:)
    CALL obj%Get(icol=2, val=rvec)
    CALL OK(SIZE(rvec) .EQ. 3, "Get real: size")
    CALL OK(ALL(ABS(rvec - [1.5_DFP, 2.5_DFP, -3.0_DFP]) .LT. tol), &
            "Get real: values")
  END BLOCK

  ! Test 3: logical column
  BLOCK
    LOGICAL(LGT), ALLOCATABLE :: lvec(:)
    CALL obj%Get(icol=3, val=lvec)
    CALL OK(SIZE(lvec) .EQ. 3, "Get logical: size")
    CALL OK(lvec(1) .AND. .NOT. lvec(2) .AND. lvec(3), &
            "Get logical: values")
  END BLOCK

  ! Test 4: String column
  BLOCK
    TYPE(String), ALLOCATABLE :: svec(:)
    CALL obj%Get(icol=4, val=svec)
    CALL OK(SIZE(svec) .EQ. 3, "Get String: size")
    CALL OK(svec(3)%chars() .EQ. "gamma", "Get String: value")
  END BLOCK

  ! Test 5: IntVector_ column
  BLOCK
    TYPE(IntVector_) :: iv
    CALL obj%Get(icol=1, val=iv)
    CALL OK(SIZE(iv%val) .EQ. 3, "Get IntVector: size")
    CALL OK(ALL(iv%val .EQ. [1, 2, 3]), "Get IntVector: values")
  END BLOCK

  ! Test 6: RealVector_ column
  BLOCK
    TYPE(RealVector_) :: rv
    CALL obj%Get(icol=2, val=rv)
    CALL OK(SIZE(rv%val) .EQ. 3, "Get RealVector: size")
    CALL OK(ABS(rv%val(2) - 2.5_DFP) .LT. tol, "Get RealVector: value")
  END BLOCK

  ! Test 7: GetColumn into an allocated array
  BLOCK
    INTEGER(I4B) :: ivec(3)
    ivec = 0
    CALL obj%GetColumn(icol=1, val=ivec)
    CALL OK(ALL(ivec .EQ. [1, 2, 3]), "GetColumn: values")
  END BLOCK

  ! Test 8: GetColumn with a column out of range changes nothing
  BLOCK
    INTEGER(I4B) :: ivec(3)
    ivec = -1
    CALL obj%GetColumn(icol=5, val=ivec)
    CALL OK(ALL(ivec .EQ. -1), "GetColumn: icol out of range")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
