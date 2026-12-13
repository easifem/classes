!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Text form of the recurrence of one node
!
! GetStringToDisplay returns the recurrence of the node as text, e.g.
! "P_2( x ) = ( x-a )* s1* P_1( x ) - b* s2* P_0( x )". The node of
! order 0 gives "P_0( x ) = 1".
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

CALL obj%Initiate(varname="x", n=n, coeff=cf, scale=sc)

! Test 1: node of order 2 refers to P_1 and P_0
BLOCK
  TYPE(String) :: astr
  CHARACTER(:), ALLOCATABLE :: s

  astr = obj%GetStringToDisplay()
  s = astr%chars()
  CALL OK(INDEX(s, "P_2( x ) = ") .EQ. 1, "string starts with P_2( x )")
  CALL OK(INDEX(s, "P_1( x )") .GT. 0, "string contains P_1( x )")
  CALL OK(INDEX(s, "P_0( x )") .GT. 0, "string contains P_0( x )")
END BLOCK

! Test 2: node of order 1
BLOCK
  CLASS(AbstractOrthopol1D_), POINTER :: p1
  TYPE(String) :: astr
  CHARACTER(:), ALLOCATABLE :: s

  p1 => obj%GetJn1Pointer()
  astr = p1%GetStringToDisplay()
  s = astr%chars()
  CALL OK(INDEX(s, "P_1( x ) = ") .EQ. 1, "string starts with P_1( x )")
  CALL OK(INDEX(s, "P_0") .GT. 0, "string contains P_0")
  NULLIFY (p1)
END BLOCK

! Test 3: node of order 0
BLOCK
  CLASS(AbstractOrthopol1D_), POINTER :: p0, p1
  TYPE(String) :: astr

  p1 => obj%GetJn1Pointer()
  p0 => p1%GetJn1Pointer()
  astr = p0%GetStringToDisplay()
  CALL OK(astr%chars() .EQ. "P_0( x ) = 1", "string of P_0 is fixed")
  NULLIFY (p0, p1)
END BLOCK

CALL obj%DEALLOCATE()

END PROGRAM main
