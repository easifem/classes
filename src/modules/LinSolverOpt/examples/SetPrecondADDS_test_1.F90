!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetPrecondADDS method of LinSolverOpt class
!
! SetPrecondADDS sets the additive Schwarz options that are given.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: LGT
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(engine="NATIVE_SERIAL")

! Test 1: set both options
BLOCK
  LOGICAL(LGT) :: adds

  CALL obj%SetPrecondADDS(p_adds_iter=3, p_adds=.FALSE.)
  CALL obj%GetParam(p_adds=adds)
  CALL OK(obj%GetAddsIter() .EQ. 3, "SetPrecondADDS iter")
  CALL OK(.NOT. adds, "SetPrecondADDS adds")
END BLOCK

! Test 2: only iter given, adds unchanged
BLOCK
  LOGICAL(LGT) :: adds

  CALL obj%SetPrecondADDS(p_adds_iter=5)
  CALL obj%GetParam(p_adds=adds)
  CALL OK(obj%GetAddsIter() .EQ. 5, "SetPrecondADDS iter only")
  CALL OK(.NOT. adds, "SetPrecondADDS keeps adds")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
