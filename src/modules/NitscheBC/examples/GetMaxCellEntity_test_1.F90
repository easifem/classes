!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Cell entity queries of a condition without cell data
!
! Before SetCellData a Nitsche condition has no cell data. See
! SetCellData_test_1 for a condition with cell data.
!
! The tests check that, without cell data:
!
! - GetMinCellEntity gives 0,
! - GetMaxCellEntity gives 0,
! - IsCellEntityPresent is false.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE NitscheBC_Class, ONLY: NitscheBC_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(NitscheBC_) :: bc

CALL e%SetQuietMode(math%yes)

! Test 1: GetMinCellEntity
CALL OK(bc%GetMinCellEntity() .EQ. 0_I4B, "GetMinCellEntity is 0")

! Test 2: GetMaxCellEntity
CALL OK(bc%GetMaxCellEntity() .EQ. 0_I4B, "GetMaxCellEntity is 0")

! Test 3: IsCellEntityPresent
CALL OK(.NOT. bc%IsCellEntityPresent(1_I4B), &
        "IsCellEntityPresent is false")

END PROGRAM main
