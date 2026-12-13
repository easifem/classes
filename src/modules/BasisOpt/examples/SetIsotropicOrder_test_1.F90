!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: SetIsotropicOrder sets the degree and the Lagrange DOF count

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj
INTEGER(I4B) :: order, anisoOrder(3)
LOGICAL(LGT) :: isIso, isAniso

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B)

! Test 1: order 3 on a triangle gives (3+1)(3+2)/2 = 10 DOFs
BLOCK
  CALL obj%SetIsotropicOrder(order=3_I4B)
  CALL obj%GetParam(order=order, isIsotropicOrder=isIso)
  CALL OK(order .EQ. 3_I4B, "order stored")
  CALL OK(isIso, "isotropic flag set")
  CALL OK(obj%GetTotalDOF() .EQ. 10_I4B, "cubic triangle DOFs")
END BLOCK

! Test 2: an isotropic order resets the anisotropic order
BLOCK
  CALL obj%SetAnisotropicOrder(anisoOrder=[2_I4B, 2_I4B])
  CALL obj%SetIsotropicOrder(order=2_I4B)
  CALL obj%GetParam(anisoOrder=anisoOrder, &
                    isAnisotropicOrder=isAniso)
  CALL OK(.NOT. isAniso, "anisotropic flag cleared")
  CALL OK(ALL(anisoOrder .EQ. 0_I4B), "anisotropic orders reset")
  CALL OK(obj%GetTotalDOF() .EQ. 6_I4B, "quadratic triangle DOFs")
END BLOCK

! Test 3: no order clears the flag and keeps order and DOF count
BLOCK
  CALL obj%SetIsotropicOrder()
  CALL obj%GetParam(order=order, isIsotropicOrder=isIso)
  CALL OK(.NOT. isIso, "flag cleared")
  CALL OK(order .EQ. 2_I4B, "order kept")
  CALL OK(obj%GetTotalDOF() .EQ. 6_I4B, "DOF count kept")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
