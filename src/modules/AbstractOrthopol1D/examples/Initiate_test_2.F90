!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Initiate an orthogonal polynomial of order 0
!
! The polynomial of order 0 is P0 = 1. It has no polynomials of lower
! order, so Jn_1 and Jn_2 are not associated.
!
! AbstractOrthopol1D_ is abstract, so the test uses the child Jacobi1D_.

PROGRAM main
USE AbstractOrthopol1D_Class, ONLY: AbstractOrthopol1D_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(Jacobi1D_) :: obj
REAL(DFP) :: cf(0:1, 2), sc(0:1, 2)

CALL e%SetQuietMode(math%yes)

cf(:, 1) = 0.0_DFP
cf(:, 2) = 0.25_DFP
sc = 1.0_DFP

! Test 1: Initiate with order 0 makes a single node with P0 = 1
BLOCK
  CLASS(AbstractOrthopol1D_), POINTER :: ptr

  CALL obj%Initiate(varname="x", n=0_I4B, coeff=cf, scale=sc)
  CALL OK(obj%GetOrder() .EQ. 0_I4B, "order is 0")
  CALL OK(obj%varname%chars() .EQ. "x", "varname is x")
  ptr => obj%GetJn1Pointer()
  CALL OK(.NOT. ASSOCIATED(ptr), "Jn_1 is not associated")
  ptr => obj%GetJn2Pointer()
  CALL OK(.NOT. ASSOCIATED(ptr), "Jn_2 is not associated")
  CALL OK(ABS(obj%EvalScalar(0.3_DFP) - 1.0_DFP) .LT. tol, "P0(0.3) = 1")
END BLOCK

! Test 2: order 2 after order 0 builds the chain and its Jn_2 link
! P2(x) = x * x - 0.25
BLOCK
  CLASS(AbstractOrthopol1D_), POINTER :: ptr

  CALL obj%Initiate(varname="x", n=2_I4B, coeff=cf, scale=sc)
  ptr => obj%GetJn2Pointer()
  CALL OK(ASSOCIATED(ptr), "Jn_2 of P2 is associated")
  CALL OK(ptr%GetOrder() .EQ. 0_I4B, "Jn_2 of P2 has order 0")
  CALL OK(ABS(obj%EvalScalar(1.0_DFP) - 0.75_DFP) .LT. tol, &
          "P2(1) = 0.75")
  NULLIFY (ptr)
END BLOCK

! Test 3: order 0 after order 2 removes the old chain
BLOCK
  CLASS(AbstractOrthopol1D_), POINTER :: ptr

  CALL obj%Initiate(varname="x", n=0_I4B, coeff=cf, scale=sc)
  CALL OK(obj%GetOrder() .EQ. 0_I4B, "order is 0 again")
  ptr => obj%GetJn1Pointer()
  CALL OK(.NOT. ASSOCIATED(ptr), "Jn_1 is not associated again")
  ptr => obj%GetJn2Pointer()
  CALL OK(.NOT. ASSOCIATED(ptr), "Jn_2 is not associated again")
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
