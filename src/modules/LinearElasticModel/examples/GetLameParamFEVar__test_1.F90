!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Lame parameters as FEVariables
!
! GetLameParamFEVar_ is GetLameParam for FEVariable_ values. The
! outputs lam and mu must be initiated before the call, with the same
! length as the inputs; the routine overwrites their values.
!
! Here E = [2.5, 5] and nu = [0.25, 0.25] are scalar nodal variables,
! so lambda = mu = [1, 2].
!
! The tests check lam and mu for (E, nu) and for (G, nu).

PROGRAM main
USE BaseType, ONLY: FEVariable_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeFEVariableScalar
USE BaseType, ONLY: TypeFEVariableSpace
USE ExceptionHandler_Class, ONLY: eh => e
USE FEVariable_Method, ONLY: NodalVariable
USE GlobalData, ONLY: DFP
USE LinearElasticModelUtility, ONLY: GetLameParamFEVar_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: expected(2) = [1.0_DFP, 2.0_DFP]
TYPE(FEVariable_) :: E, G, nu, lam, mu

CALL eh%SetQuietMode(math%yes)

E = NodalVariable([2.5_DFP, 5.0_DFP], TypeFEVariableScalar, &
                  TypeFEVariableSpace)
G = NodalVariable([1.0_DFP, 2.0_DFP], TypeFEVariableScalar, &
                  TypeFEVariableSpace)
nu = NodalVariable([0.25_DFP, 0.25_DFP], TypeFEVariableScalar, &
                   TypeFEVariableSpace)

! Test 1: E and nu
lam = NodalVariable([0.0_DFP, 0.0_DFP], TypeFEVariableScalar, &
                    TypeFEVariableSpace)
mu = lam
CALL GetLameParamFEVar_(lam=lam, mu=mu, youngsModulus=E, &
                        poissonRatio=nu)
CALL OK(ALL(ABS(lam%val(1:2) - expected) .LT. tol), "E and nu: lambda")
CALL OK(ALL(ABS(mu%val(1:2) - expected) .LT. tol), "E and nu: mu")

! Test 2: G and nu
lam = NodalVariable([0.0_DFP, 0.0_DFP], TypeFEVariableScalar, &
                    TypeFEVariableSpace)
mu = lam
CALL GetLameParamFEVar_(lam=lam, mu=mu, shearModulus=G, poissonRatio=nu)
CALL OK(ALL(ABS(lam%val(1:2) - expected) .LT. tol), "G and nu: lambda")
CALL OK(ALL(ABS(mu%val(1:2) - expected) .LT. tol), "G and nu: mu")

END PROGRAM main
