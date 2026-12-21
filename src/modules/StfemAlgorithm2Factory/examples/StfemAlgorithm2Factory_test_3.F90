!> author: Shion Shimizu
! date: 2026-12-19
! summary: StfemAlgorithm2Factory with the name "LCV"
!
! A name that starts with "LCV" (case is ignored) gives an
! LCVStfemAlgorithm2_. Its alpha is 1 until ImportFromToml or Initiate
! sets it.

PROGRAM main
USE AbstractStfemAlgorithm2_Class, ONLY: AbstractStfemAlgorithm2_
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LCVStfemAlgorithm2_Class, ONLY: LCVStfemAlgorithm2_
USE StfemAlgorithm2FactoryUtility, ONLY: StfemAlgorithm2Factory
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: names(3) = ["LCV               ", &
                                       "lcv               ", &
                                       "LCVStfemAlgorithm2"]
CLASS(AbstractStfemAlgorithm2_), POINTER :: obj
INTEGER(I4B) :: ii
LOGICAL :: isok

CALL e%SetQuietMode(math%yes)

names_loop: DO ii = 1, SIZE(names)
  obj => StfemAlgorithm2Factory(name=TRIM(names(ii)))
  CALL OK(ASSOCIATED(obj), TRIM(names(ii))//": associated")
  IF (.NOT. ASSOCIATED(obj)) CYCLE names_loop

  isok = .FALSE.
  SELECT TYPE (obj)
  TYPE IS (LCVStfemAlgorithm2_)
    isok = ABS(obj%alpha - 1.0_DFP) .LT. 1.0E-12_DFP
  END SELECT
  CALL OK(isok, TRIM(names(ii))//": LCVStfemAlgorithm2_ with alpha = 1")

  CALL obj%DEALLOCATE()
  DEALLOCATE (obj)
END DO names_loop

END PROGRAM main
