!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing ImportFromToml for the other preconditioners
!
! Reads the IS, ADDS, SSOR, SAINV, SAAMG and ILUC tables of
! ImportFromToml_test_2.toml.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypePrecondOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: LGT
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_2.toml"

CALL e%SetQuietMode(math%yes)

! Test 1: I+S preconditioner
BLOCK
  TYPE(LinSolverOpt_) :: obj

  CALL obj%ImportFromToml(tomlName="isSolver", filename=filename)
  CALL OK(obj%GetPreconditionName() .EQ. TypePrecondOpt%is, &
          "ImportFromToml is name")
  CALL OK(obj%GetIsM() .EQ. 4, "ImportFromToml is m")
  CALL OK(ABS(obj%GetIsAlpha() - 0.5_DFP) .LT. tol, &
          "ImportFromToml is alpha")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: additive Schwarz preconditioner
BLOCK
  TYPE(LinSolverOpt_) :: obj
  LOGICAL(LGT) :: adds

  CALL obj%ImportFromToml(tomlName="addsSolver", filename=filename)
  CALL obj%GetParam(p_adds=adds)
  CALL OK(obj%GetPreconditionName() .EQ. TypePrecondOpt%adds, &
          "ImportFromToml adds name")
  CALL OK(obj%GetAddsIter() .EQ. 3, "ImportFromToml adds iter")
  CALL OK(.NOT. adds, "ImportFromToml adds isAdditiveSchwarz")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: SSOR preconditioner
BLOCK
  TYPE(LinSolverOpt_) :: obj

  CALL obj%ImportFromToml(tomlName="ssorSolver", filename=filename)
  CALL OK(obj%GetPreconditionName() .EQ. TypePrecondOpt%ssor, &
          "ImportFromToml ssor name")
  CALL OK(ABS(obj%GetSsorOmega() - 0.7_DFP) .LT. tol, &
          "ImportFromToml ssor omega")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: SAINV preconditioner
BLOCK
  TYPE(LinSolverOpt_) :: obj

  CALL obj%ImportFromToml(tomlName="sainvSolver", filename=filename)
  CALL OK(obj%GetPreconditionName() .EQ. TypePrecondOpt%sainv, &
          "ImportFromToml sainv name")
  CALL OK(ABS(obj%GetSainvDrop() - 0.2_DFP) .LT. tol, &
          "ImportFromToml sainv drop")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 5: SA-AMG preconditioner
BLOCK
  TYPE(LinSolverOpt_) :: obj

  CALL obj%ImportFromToml(tomlName="saamgSolver", filename=filename)
  CALL OK(obj%GetPreconditionName() .EQ. TypePrecondOpt%saamg, &
          "ImportFromToml saamg name")
  CALL OK(ABS(obj%GetSaamgTheta() - 0.1_DFP) .LT. tol, &
          "ImportFromToml saamg theta")
  CALL OK(obj%GetSaamgUnsym(), "ImportFromToml saamg unsym")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 6: Crout ILU preconditioner
BLOCK
  TYPE(LinSolverOpt_) :: obj

  CALL obj%ImportFromToml(tomlName="ilucSolver", filename=filename)
  CALL OK(obj%GetPreconditionName() .EQ. TypePrecondOpt%iluc, &
          "ImportFromToml iluc name")
  CALL OK(ABS(obj%GetIlucDrop() - 0.02_DFP) .LT. tol, &
          "ImportFromToml iluc drop")
  CALL OK(ABS(obj%GetIlucRate() - 4.0_DFP) .LT. tol, &
          "ImportFromToml iluc rate")
  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
