!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Young's modulus as an FEVariable
!
! GetYoungsModulusFEVar is GetYoungsModulus for FEVariable_ values, so
! the constants can vary in space. Here G and nu are scalar nodal
! variables with two values: G = [1, 2] and nu = [0.25, 0.25]. So
! E = 2 G (1 + nu) = [2.5, 5].
!
! The tests check that:
!
! - E given is returned as it is,
! - G and nu give E = [2.5, 5].

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpace
USE ExceptionHandler_Class, ONLY: eh => e
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE LinearElasticModelUtility, ONLY: GetYoungsModulusFEVar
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

! Test 1: E is given
ans = GetYoungsModulusFEVar(E=E, nu=nu)
CALL OK(ALL(ABS(ans%val(1:2) - [2.5_DFP, 5.0_DFP]) .LT. tol), "E given")

! Test 2: G and nu
ans = GetYoungsModulusFEVar(G=G, nu=nu)
CALL OK(ALL(ABS(ans%val(1:2) - [2.5_DFP, 5.0_DFP]) .LT. tol), &
        "G and nu")

END PROGRAM main
