!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Deallocate resets dofType and transformType

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE OneDimBasisOpt_Class, ONLY: OneDimBasisOpt_
USE OneDimBasisOpt_Class, ONLY: TypeOneDimBasisOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(OneDimBasisOpt_) :: obj
INTEGER(I4B) :: dofType, transformType, dofType0, transformType0

CALL e%SetQuietMode(math%yes)

CALL TypeOneDimBasisOpt%GetParam(dofType=dofType0, &
                                 transformType=transformType0)

CALL obj%Initiate(baseContinuity="H1", baseInterpolation="Lagrange", &
                  order=1_I4B, quadratureOrder=2_I4B)
CALL obj%SetParam(dofType=2_I4B, transformType=3_I4B)

CALL obj%DEALLOCATE()

! Test 1: dofType and transformType go back to the default values
BLOCK
  CALL obj%GetParam(dofType=dofType, transformType=transformType)
  CALL OK(dofType .EQ. dofType0, "dofType is the default")
  CALL OK(transformType .EQ. transformType0, &
          "transformType is the default")
END BLOCK

END PROGRAM main
