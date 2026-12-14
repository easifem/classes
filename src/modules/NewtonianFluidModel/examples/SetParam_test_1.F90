!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set and get the dynamic viscosity of a Newtonian fluid
!
! SetParam sets the dynamic viscosity mu. GetParam and
! GetDynamicViscosity return it.
!
! The tests check that:
!
! - a new model has mu = 0,
! - SetParam sets mu, and GetParam and GetDynamicViscosity return it,
! - SetParam without dynamicViscosity keeps mu,
! - GetParam without dynamicViscosity does nothing.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE NewtonianFluidModel_Class, ONLY: NewtonianFluidModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(NewtonianFluidModel_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: a new model has mu = 0
BLOCK
  CALL OK(ABS(obj%GetDynamicViscosity()) .LT. tol, "new model: mu = 0")
END BLOCK

! Test 2: SetParam sets mu
BLOCK
  REAL(DFP) :: mu
  CALL obj%SetParam(dynamicViscosity=1.0E-3_DFP)
  mu = -1.0_DFP
  CALL obj%GetParam(dynamicViscosity=mu)
  CALL OK(ABS(mu - 1.0E-3_DFP) .LT. tol, "GetParam returns mu")
  CALL OK(ABS(obj%GetDynamicViscosity() - 1.0E-3_DFP) .LT. tol, &
          "GetDynamicViscosity returns mu")
END BLOCK

! Test 3: SetParam without dynamicViscosity keeps mu
BLOCK
  CALL obj%SetParam()
  CALL OK(ABS(obj%GetDynamicViscosity() - 1.0E-3_DFP) .LT. tol, &
          "SetParam without argument keeps mu")
END BLOCK

! Test 4: GetParam without dynamicViscosity does nothing
BLOCK
  CALL obj%GetParam()
  CALL OK(ABS(obj%GetDynamicViscosity() - 1.0E-3_DFP) .LT. tol, &
          "GetParam without argument")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
