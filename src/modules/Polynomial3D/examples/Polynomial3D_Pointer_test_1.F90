!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Construct a 3D polynomial with Polynomial3D_Pointer
!
! Polynomial3D_Pointer allocates a new Polynomial3D_ and returns a
! pointer to it. The caller must deallocate the pointer.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Polynomial3D_Class, ONLY: Polynomial3D_
USE Polynomial3D_Class, ONLY: Polynomial3D_Pointer
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: degree(2, 3)
CLASS(Polynomial3D_), POINTER :: ptr => NULL()

CALL e%SetQuietMode(math%yes)

! f = x y z + 2
degree(1, :) = [1, 1, 1]
degree(2, :) = [0, 0, 0]
ptr => Polynomial3D_Pointer(coeff=[1.0_DFP, 2.0_DFP], degree=degree, &
                            varname1="x", varname2="y", varname3="z")

! Test 1: the pointer is associated
BLOCK
  CALL OK(ASSOCIATED(ptr), "pointer is associated")
END BLOCK

! Test 2: the object holds the terms
BLOCK
  CALL OK(SIZE(ptr%GetCoeff()) .EQ. 2, "two terms")
  CALL OK(ptr%GetOrder() .EQ. 3, "order 3")
END BLOCK

CALL ptr%DEALLOCATE()
DEALLOCATE (ptr)

END PROGRAM main
