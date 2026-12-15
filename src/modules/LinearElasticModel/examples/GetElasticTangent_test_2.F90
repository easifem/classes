!> author: Shion Shimizu
! date: 2026-11-26
! summary: Elastic tangent of the other elasticity types
!
! Orthotropic: the tangent times the compliance of the engineering
! constants is the identity. Transversely isotropic: about z it is the
! orthotropic tangent of the constants of its axis. About x and y it is
! the tangent about z with the axes permuted. Anisotropic: the tangent
! of the upper triangle is the stiffness.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElasticityOpt_Class, ONLY: TypeElasticityOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinearElasticModel_Class, ONLY: LinearElasticModel_
USE Test_Method, ONLY: OK

IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
REAL(DFP), PARAMETER :: cons(9) = [100.0_DFP, 50.0_DFP, 25.0_DFP, &
                                   0.2_DFP, 0.1_DFP, 0.3_DFP, &
                                   20.0_DFP, 10.0_DFP, 15.0_DFP]
REAL(DFP), PARAMETER :: tprops(5) = [100.0_DFP, 40.0_DFP, 0.25_DFP, &
                                     0.2_DFP, 15.0_DFP]

CALL e%SetQuietMode(math%yes)

! Test 1: orthotropic
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: Ce(6, 6), S(6, 6)

  CALL obj%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL obj%GetElasticTangent(props=cons, Ce=Ce)

  ! compliance of the engineering constants; shear xy, yz, xz
  S = math%zero
  S(1, 1) = math%one / cons(1)
  S(2, 2) = math%one / cons(2)
  S(3, 3) = math%one / cons(3)
  S(1, 2) = -cons(4) / cons(1)
  S(1, 3) = -cons(5) / cons(1)
  S(2, 3) = -cons(6) / cons(2)
  S(2, 1) = S(1, 2)
  S(3, 1) = S(1, 3)
  S(3, 2) = S(2, 3)
  S(4, 4) = math%one / cons(7)
  S(5, 5) = math%one / cons(9)
  S(6, 6) = math%one / cons(8)

  CALL OK(MAXVAL(ABS(MATMUL(Ce, S) - Identity6())) .LT. tol, &
          "GetElasticTangent: orthotropic, C S = I")
  CALL OK(MAXVAL(ABS(Ce - TRANSPOSE(Ce))) .LT. tol, &
          "GetElasticTangent: orthotropic, symmetric")
END BLOCK

! Test 2: transversely isotropic about z
BLOCK
  TYPE(LinearElasticModel_) :: obj, ortho
  REAL(DFP) :: Ce(6, 6), Co(6, 6)

  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                             symmetryAxis=3)
  CALL obj%GetElasticTangent(props=tprops, Ce=Ce)

  ! E_p, E_p, E_n, nu_p, nu_pn, nu_pn, G_p = E_p / (2 (1 + nu_p)), G_pn
  CALL ortho%SetElasticityType(TypeElasticityOpt%orthotropic)
  CALL ortho%GetElasticTangent(props=[100.0_DFP, 100.0_DFP, 40.0_DFP, &
                                      0.25_DFP, 0.2_DFP, 0.2_DFP, &
                                      40.0_DFP, 15.0_DFP, 15.0_DFP], Ce=Co)

  CALL OK(MAXVAL(ABS(Ce - Co)) .LT. tol, &
          "GetElasticTangent: transversely isotropic about z")
END BLOCK

! Test 3: transversely isotropic about x and y, the axes permuted
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: Cz(6, 6), Cx(6, 6), Cy(6, 6)
  ! Voigt components of the axes x, y, z taken from z, x, y; and from
  ! x, z, y
  INTEGER(I4B), PARAMETER :: px(6) = [3, 1, 2, 6, 4, 5]
  INTEGER(I4B), PARAMETER :: py(6) = [1, 3, 2, 6, 5, 4]

  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                             symmetryAxis=3)
  CALL obj%GetElasticTangent(props=tprops, Ce=Cz)
  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                             symmetryAxis=1)
  CALL obj%GetElasticTangent(props=tprops, Ce=Cx)
  CALL obj%SetElasticityType(TypeElasticityOpt%transIsotropic, &
                             symmetryAxis=2)
  CALL obj%GetElasticTangent(props=tprops, Ce=Cy)

  CALL OK(MAXVAL(ABS(Cx - Cz(px, px))) .LT. tol, &
          "GetElasticTangent: transversely isotropic about x")
  CALL OK(MAXVAL(ABS(Cy - Cz(py, py))) .LT. tol, &
          "GetElasticTangent: transversely isotropic about y")
END BLOCK

! Test 4: anisotropic, the stiffness again
BLOCK
  TYPE(LinearElasticModel_) :: obj
  REAL(DFP) :: C(6, 6), Ce(6, 6), props(21)
  INTEGER(I4B) :: ii, jj, kk

  CALL obj%SetElasticityType(TypeElasticityOpt%anisotropic)
  C = TestStiffness()
  kk = 0
  DO ii = 1, 6
    DO jj = ii, 6
      kk = kk + 1
      props(kk) = C(ii, jj)
    END DO
  END DO
  CALL obj%GetElasticTangent(props=props, Ce=Ce)

  CALL OK(ALL(Ce .EQ. C), "GetElasticTangent: anisotropic")
END BLOCK

CONTAINS

! 6x6 identity
FUNCTION Identity6() RESULT(ans)
  REAL(DFP) :: ans(6, 6)
  INTEGER(I4B) :: ii

  ans = math%zero
  DO ii = 1, 6
    ans(ii, ii) = math%one
  END DO
END FUNCTION Identity6

! symmetric positive definite stiffness with every entry nonzero
FUNCTION TestStiffness() RESULT(ans)
  REAL(DFP) :: ans(6, 6)
  REAL(DFP) :: B(6, 6)
  INTEGER(I4B) :: ii, jj

  DO jj = 1, 6
    DO ii = 1, 6
      B(ii, jj) = REAL(MOD(3 * ii + 5 * jj, 7), DFP) / 7.0_DFP
    END DO
  END DO
  ans = 10.0_DFP * MATMUL(TRANSPOSE(B), B)
  DO ii = 1, 6
    ans(ii, ii) = ans(ii, ii) + 50.0_DFP
  END DO
END FUNCTION TestStiffness

END PROGRAM main
