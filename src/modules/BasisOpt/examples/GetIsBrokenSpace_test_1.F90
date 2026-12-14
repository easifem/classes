!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: GetIsBrokenSpace reports the broken-space flag

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE
TYPE(BasisOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: the default is false
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B)
  CALL OK(.NOT. obj%GetIsBrokenSpace(), "default is false")
END BLOCK

! Test 2: isBrokenSpace in Initiate sets the flag
BLOCK
  CALL obj%Initiate(elemType=TypeElemNameOpt%Triangle, nsd=2_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=1_I4B, isBrokenSpace=math%yes)
  CALL OK(obj%GetIsBrokenSpace(), "set by Initiate")
END BLOCK

! Test 3: SetParam can clear the flag
BLOCK
  CALL obj%SetParam(isBrokenSpace=math%no)
  CALL OK(.NOT. obj%GetIsBrokenSpace(), "cleared by SetParam")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
