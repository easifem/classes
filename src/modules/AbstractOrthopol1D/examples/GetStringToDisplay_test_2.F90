!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: GetStringToDisplay uses the variable name of the polynomial
!
! The polynomial has the variable name "t". The text of every order must
! show "t" in all places, also in the factor "( t-a )", and never "x".
!
! AbstractOrthopol1D_ is abstract, so the test uses the child Jacobi1D_.

PROGRAM main
USE AbstractOrthopol1D_Class, ONLY: AbstractOrthopol1D_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 2
TYPE(Jacobi1D_) :: obj
REAL(DFP) :: cf(0:n - 1, 2), sc(0:n - 1, 2)

CALL e%SetQuietMode(math%yes)

cf(:, 1) = 0.0_DFP
cf(0, 2) = 2.0_DFP
cf(1, 2) = 1.0_DFP / 3.0_DFP
sc = 1.0_DFP

CALL obj%Initiate(varname="t", n=n, coeff=cf, scale=sc)

! Test 1: order 2
BLOCK
  TYPE(String) :: astr
  CHARACTER(:), ALLOCATABLE :: s

  astr = obj%GetStringToDisplay()
  s = astr%chars()
  CALL OK(INDEX(s, "P_2( t ) = ( t-") .EQ. 1, "order 2: factor uses t")
  CALL OK(INDEX(s, "x") .EQ. 0, "order 2: string has no x")
END BLOCK

! Test 2: order 1
BLOCK
  CLASS(AbstractOrthopol1D_), POINTER :: p1
  TYPE(String) :: astr
  CHARACTER(:), ALLOCATABLE :: s

  p1 => obj%GetJn1Pointer()
  astr = p1%GetStringToDisplay()
  s = astr%chars()
  CALL OK(INDEX(s, "P_1( t ) = ( t-") .EQ. 1, "order 1: factor uses t")
  CALL OK(INDEX(s, "x") .EQ. 0, "order 1: string has no x")
  NULLIFY (p1)
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
