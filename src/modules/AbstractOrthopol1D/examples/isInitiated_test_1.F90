!> author: Vikas Sharma, Ph. D.
! date: 2026-12-15
! summary: Check whether an orthogonal polynomial is initiated
!
! isInitiated is true after Initiate, for every order. It is false for a
! new object and after DEALLOCATE.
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

INTEGER(I4B), PARAMETER :: n = 3
TYPE(Jacobi1D_) :: obj
REAL(DFP) :: cf(0:n - 1, 2), sc(0:n - 1, 2)

CALL e%SetQuietMode(math%yes)

cf(:, 1) = 0.0_DFP
cf(:, 2) = 0.25_DFP
sc = 1.0_DFP

! Test 1: a new object is not initiated
CALL OK(.NOT. obj%isInitiated(), "new object is not initiated")

! Test 2: every polynomial of the chain is initiated, order 0 included
BLOCK
  CLASS(AbstractOrthopol1D_), POINTER :: ptr
  INTEGER(I4B) :: ii

  CALL obj%Initiate(varname="x", n=n, coeff=cf, scale=sc)
  CALL OK(obj%isInitiated(), "order 3 is initiated")

  ptr => obj%GetJn1Pointer()
  DO ii = n - 1, 0, -1
    CALL OK(ptr%GetOrder() .EQ. ii, "order along the chain")
    CALL OK(ptr%isInitiated(), "polynomial of the chain is initiated")
    ptr => ptr%GetJn1Pointer()
  END DO
  NULLIFY (ptr)
END BLOCK

! Test 3: DEALLOCATE clears the status
BLOCK
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isInitiated(), "not initiated after DEALLOCATE")
END BLOCK

! Test 4: an object of order 0 is initiated
BLOCK
  CALL obj%Initiate(varname="x", n=0_I4B, coeff=cf, scale=sc)
  CALL OK(obj%isInitiated(), "order 0 is initiated")
  CALL obj%DEALLOCATE()
  CALL OK(.NOT. obj%isInitiated(), &
          "order 0 is not initiated after DEALLOCATE")
END BLOCK

END PROGRAM main
