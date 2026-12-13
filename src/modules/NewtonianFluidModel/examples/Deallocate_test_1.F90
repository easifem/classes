!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate a Newtonian fluid model
!
! Deallocate sets mu to zero and calls the Deallocate of
! AbstractMaterialModel_, which clears the name and the init status.
!
! The tests check that, after Deallocate:
!
! - mu is zero,
! - the model is not initiated,
! - GetName returns an empty string.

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

CALL obj%SetName("water")
CALL obj%SetParam(dynamicViscosity=1.0E-3_DFP)
CALL obj%SetIsInitiated(math%yes)

CALL obj%DEALLOCATE()

! Test 1: mu is zero
BLOCK
  CALL OK(ABS(obj%GetDynamicViscosity()) .LT. tol, "mu = 0")
END BLOCK

! Test 2: the model is not initiated
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "not initiated")
END BLOCK

! Test 3: the name is empty
BLOCK
  CALL OK(LEN(obj%GetName()) .EQ. 0, "name is empty")
END BLOCK

END PROGRAM main
