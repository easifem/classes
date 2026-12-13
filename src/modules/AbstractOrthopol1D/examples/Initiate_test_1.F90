!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Build the three-term recurrence tree with Initiate
!
! Initiate builds a tree of orthogonal polynomials of order n, n-1, ...,
! 0. Each node points to the node of order n-1 (Jn_1) and of order n-2
! (Jn_2).
!
! AbstractOrthopol1D_ is abstract, so the test uses the child Jacobi1D_.
! The recurrence coefficients are those of monic Legendre polynomials.

PROGRAM main
USE AbstractOrthopol1D_Class, ONLY: AbstractOrthopol1D_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
TYPE(Jacobi1D_) :: obj
REAL(DFP) :: cf(0:n - 1, 2), sc(0:n - 1, 2)

CALL e%SetQuietMode(math%yes)

CALL MonicLegendreCoeff(n, cf, sc)
CALL obj%Initiate(varname="x", n=n, coeff=cf, scale=sc)

! Test 1: order, variable name and initiation status of the top node
BLOCK
  CALL OK(obj%GetOrder() .EQ. n, "order of top node is n")
  CALL OK(obj%varname%chars() .EQ. "x", "varname is x")
  CALL OK(obj%isInitiated(), "isInitiated is true")
END BLOCK

! Test 2: Jn_1 points to the nodes of order n-1, n-2, ..., 0
BLOCK
  CLASS(AbstractOrthopol1D_), POINTER :: ptr
  INTEGER(I4B) :: ii

  ptr => obj%GetJn1Pointer()
  DO ii = n - 1, 0, -1
    CALL OK(ASSOCIATED(ptr), "Jn_1 chain has a node of order n-1")
    CALL OK(ptr%GetOrder() .EQ. ii, "order along Jn_1 chain")
    ptr => ptr%GetJn1Pointer()
  END DO
  CALL OK(.NOT. ASSOCIATED(ptr), "Jn_1 of order 0 is not associated")
  NULLIFY (ptr)
END BLOCK

! Test 3: Jn_2 is the same node as Jn_1%Jn_1
BLOCK
  CLASS(AbstractOrthopol1D_), POINTER :: p1, p2, p11

  p1 => obj%GetJn1Pointer()
  p2 => obj%GetJn2Pointer()
  p11 => p1%GetJn1Pointer()
  CALL OK(ASSOCIATED(p2, p11), "Jn_2 of P3 is Jn_1 of P2")
  CALL OK(p2%GetOrder() .EQ. n - 2, "order of Jn_2 is n-2")

  ! P2 points to P0 with Jn_2
  p2 => p1%GetJn2Pointer()
  CALL OK(ASSOCIATED(p2), "Jn_2 of P2 is associated")
  CALL OK(p2%GetOrder() .EQ. 0_I4B, "Jn_2 of P2 has order 0")

  ! P1 has no Jn_2
  p2 => p11%GetJn2Pointer()
  CALL OK(.NOT. ASSOCIATED(p2), "Jn_2 of P1 is not associated")
  NULLIFY (p1, p2, p11)
END BLOCK

! Test 4: a second Initiate replaces the old tree
BLOCK
  REAL(DFP) :: c1(0:0, 2), s1(0:0, 2)
  CLASS(AbstractOrthopol1D_), POINTER :: ptr

  CALL MonicLegendreCoeff(1_I4B, c1, s1)
  CALL obj%Initiate(varname="y", n=1_I4B, coeff=c1, scale=s1)
  CALL OK(obj%GetOrder() .EQ. 1_I4B, "order after second Initiate")
  CALL OK(obj%varname%chars() .EQ. "y", "varname after second Initiate")
  ptr => obj%GetJn1Pointer()
  CALL OK(ptr%GetOrder() .EQ. 0_I4B, "Jn_1 has order 0")
  ptr => obj%GetJn2Pointer()
  CALL OK(.NOT. ASSOCIATED(ptr), "Jn_2 of P1 is not associated")
  NULLIFY (ptr)
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Recurrence coefficients of monic Legendre polynomials:
! P_{k+1} = x P_k - beta_k P_{k-1}, beta_k = k^2/(4k^2-1)
SUBROUTINE MonicLegendreCoeff(nn, c, s)
  INTEGER(I4B), INTENT(IN) :: nn
  REAL(DFP), INTENT(OUT) :: c(0:nn - 1, 2)
  REAL(DFP), INTENT(OUT) :: s(0:nn - 1, 2)
  INTEGER(I4B) :: k

  c(:, 1) = 0.0_DFP
  c(0, 2) = 2.0_DFP
  DO k = 1, nn - 1
    c(k, 2) = REAL(k * k, DFP) / REAL(4 * k * k - 1, DFP)
  END DO
  s = 1.0_DFP
END SUBROUTINE MonicLegendreCoeff

END PROGRAM main
