!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Shear modulus as an FEVariable
!
! GetShearModulusFEVar is GetShearModulus for FEVariable_ values, so
! the constants can vary in space. Here E and nu are scalar nodal
! variables with two values: E = [2.5, 5] and nu = [0.25, 0.25]. So
! G = E / (2 (1 + nu)) = [1, 2].
!
! The tests check that:
!
! - G given is returned as it is,
! - E and nu give G = [1, 2].

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpace
USE ExceptionHandler_Class, ONLY: eh => e
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE LinearElasticModelUtility, ONLY: GetShearModulusFEVar
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(FEVariable_) :: E, G, nu, ans

CALL eh%SetQuietMode(math%yes)

E = NodalVariable([2.5_DFP, 5.0_DFP], TypeFEVariableScalar, &
                  TypeFEVariableSpace)
G = NodalVariable([1.0_DFP, 2.0_DFP], TypeFEVariableScalar, &
                  TypeFEVariableSpace)
nu = NodalVariable([0.25_DFP, 0.25_DFP], TypeFEVariableScalar, &
                   TypeFEVariableSpace)

! Test 1: G is given
ans = GetShearModulusFEVar(G=G, nu=nu)
CALL OK(ALL(ABS(ans%val(1:2) - [1.0_DFP, 2.0_DFP]) .LT. tol), "G given")

! Test 2: E and nu
ans = GetShearModulusFEVar(E=E, nu=nu)
CALL OK(ALL(ABS(ans%val(1:2) - [1.0_DFP, 2.0_DFP]) .LT. tol), &
        "E and nu")

END PROGRAM main
