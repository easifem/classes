!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the data vector of a Newtonian fluid
!
! The data vector of NewtonianFluidModel_ has one value, the dynamic
! viscosity mu. SetData reads DATA(1); GetData writes mu in DATA(1).
!
! The tests check that:
!
! - GetDataSize returns 1,
! - SetData sets mu from DATA(1),
! - GetData writes mu in DATA(1) and returns tsize = 1, and leaves the
!   other entries of DATA unchanged.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE NewtonianFluidModel_Class, ONLY: NewtonianFluidModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(NewtonianFluidModel_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: GetDataSize returns 1
BLOCK
  CALL OK(obj%GetDataSize() .EQ. 1, "GetDataSize = 1")
END BLOCK

! Test 2: SetData sets mu from DATA(1)
BLOCK
  CALL obj%SetData([2.0_DFP])
  CALL OK(ABS(obj%GetDynamicViscosity() - 2.0_DFP) .LT. tol, &
          "SetData sets mu")
END BLOCK

! Test 3: GetData writes mu in DATA(1)
BLOCK
  REAL(DFP) :: vals(3)
  INTEGER(I4B) :: tsize
  vals = -1.0_DFP
  CALL obj%GetData(DATA=vals, tsize=tsize)
  CALL OK(tsize .EQ. 1, "GetData: tsize = 1")
  CALL OK(ABS(vals(1) - 2.0_DFP) .LT. tol, "GetData: DATA(1) = mu")
  CALL OK(ALL(ABS(vals(2:3) + 1.0_DFP) .LT. tol), &
          "GetData: other entries unchanged")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
