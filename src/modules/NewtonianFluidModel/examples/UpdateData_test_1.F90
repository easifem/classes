!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Update the data vector of a Newtonian fluid
!
! The viscosity of NewtonianFluidModel_ does not depend on the state,
! so UpdateData only writes the current mu in DATA(1). It should return
! tsize = 1, the number of values written.
!
! The tests check that:
!
! - UpdateData writes mu in DATA(1),
! - UpdateData returns tsize = 1.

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
REAL(DFP) :: vals(1)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL obj%SetParam(dynamicViscosity=3.0_DFP)

vals = 0.0_DFP
tsize = -1
CALL obj%UpdateData(DATA=vals, tsize=tsize)

! Test 1: UpdateData writes mu in DATA(1)
BLOCK
  CALL OK(ABS(vals(1) - 3.0_DFP) .LT. tol, "UpdateData: DATA(1) = mu")
END BLOCK

! Test 2: UpdateData returns tsize = 1
BLOCK
  CALL OK(tsize .EQ. 1, "UpdateData: tsize = 1")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
