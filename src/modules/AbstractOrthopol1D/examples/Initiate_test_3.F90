!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: The unique ID of a polynomial uses its order and variable name
!
! Initiate sets the component uid of every polynomial in the chain. The
! uid is the hash of the string returned by GetStringForUID. For
! Jacobi1D_ of order 3 and variable x this string is "P3x".
!
! AbstractOrthopol1D_ is abstract, so the test uses the child Jacobi1D_.

PROGRAM main
USE AbstractOrthopol1D_Class, ONLY: AbstractOrthopol1D_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HashingUtility, ONLY: StringToUID
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 3
TYPE(Jacobi1D_) :: obj, obj2
REAL(DFP) :: cf(0:n - 1, 2), sc(0:n - 1, 2)

CALL e%SetQuietMode(math%yes)

cf(:, 1) = 0.0_DFP
cf(:, 2) = 0.25_DFP
sc = 1.0_DFP

CALL obj%Initiate(varname="x", n=n, coeff=cf, scale=sc)
CALL obj2%Initiate(varname="t", n=n, coeff=cf, scale=sc)

! Test 1: the uid is the hash of the order and the variable name
BLOCK
  CALL OK(obj%uid .EQ. StringToUID("P3x"), "uid of P3 in x")
  CALL OK(obj2%uid .EQ. StringToUID("P3t"), "uid of P3 in t")
  CALL OK(obj%uid .NE. obj2%uid, "uid depends on the variable name")
END BLOCK

! Test 2: the polynomial of lower order follows the same rule
BLOCK
  CLASS(AbstractOrthopol1D_), POINTER :: ptr

  ptr => obj%GetJn1Pointer()
  CALL OK(ptr%uid .EQ. StringToUID("P2x"), "uid of P2 in x")
  NULLIFY (ptr)
END BLOCK

! Test 3: a second Initiate with a new name changes the uid
BLOCK
  CALL obj%Initiate(varname="t", n=n, coeff=cf, scale=sc)
  CALL OK(obj%uid .EQ. obj2%uid, "same order and name, same uid")
END BLOCK

CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()

END PROGRAM main
