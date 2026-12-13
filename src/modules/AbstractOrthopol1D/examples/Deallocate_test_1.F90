!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Deallocate the recurrence tree of an orthogonal polynomial
!
! DEALLOCATE frees all nodes of the tree, resets the order and the
! recurrence data, and clears uid and varname. The object can be
! initiated again.
!
! AbstractOrthopol1D_ is abstract, so the test uses the child Jacobi1D_.

PROGRAM main
USE AbstractOrthopol1D_Class, ONLY: AbstractOrthopol1D_
USE AbstractOrthopol1D_Class, ONLY: AbstractOrthopol1DDeallocate
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Jacobi1D_Class, ONLY: Jacobi1D_
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B), PARAMETER :: n = 4
TYPE(Jacobi1D_) :: obj
REAL(DFP) :: cf(0:n - 1, 2), sc(0:n - 1, 2)

CALL e%SetQuietMode(math%yes)

cf(:, 1) = 0.0_DFP
cf(:, 2) = 0.25_DFP
sc = 1.0_DFP

! Test 1: DEALLOCATE frees the tree and resets the data
BLOCK
  CLASS(AbstractOrthopol1D_), POINTER :: ptr

  CALL obj%Initiate(varname="x", n=n, coeff=cf, scale=sc)
  CALL obj%DEALLOCATE()

  CALL OK(obj%GetOrder() .EQ. 0_I4B, "order is 0")
  CALL OK(.NOT. obj%isInitiated(), "isInitiated is false")
  ptr => obj%GetJn1Pointer()
  CALL OK(.NOT. ASSOCIATED(ptr), "Jn_1 is not associated")
  ptr => obj%GetJn2Pointer()
  CALL OK(.NOT. ASSOCIATED(ptr), "Jn_2 is not associated")
  CALL OK(obj%uid .EQ. 0_I4B, "uid is 0")
  CALL OK(obj%varname%chars() .EQ. "", "varname is empty")
END BLOCK

! Test 2: a deallocated object can be initiated again
BLOCK
  CALL obj%Initiate(varname="t", n=n, coeff=cf, scale=sc)
  CALL OK(obj%GetOrder() .EQ. n, "order after Initiate again")
  CALL OK(obj%isInitiated(), "isInitiated after Initiate again")
END BLOCK

! Test 3: DEALLOCATE of an empty object does nothing harmful
BLOCK
  CALL obj%DEALLOCATE()
  CALL obj%DEALLOCATE()
  CALL OK(obj%GetOrder() .EQ. 0_I4B, "second DEALLOCATE keeps order 0")
END BLOCK

! Test 4: the generic AbstractOrthopol1DDeallocate does the same
BLOCK
  CALL obj%Initiate(varname="x", n=n, coeff=cf, scale=sc)
  CALL AbstractOrthopol1DDeallocate(obj)
  CALL OK(.NOT. obj%isInitiated(), &
          "AbstractOrthopol1DDeallocate frees the tree")
END BLOCK

END PROGRAM main
