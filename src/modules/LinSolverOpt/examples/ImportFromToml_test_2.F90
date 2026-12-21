!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing ImportFromToml (toml file) of LinSolverOpt class
!
! Reads the [iluSolver], [hybridSolver] and [ilutpSolver] tables of
! ImportFromToml_test_2.toml. Each has a precondition table and a
! table of options for the chosen preconditioner.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
CHARACTER(*), PARAMETER :: filename = "./ImportFromToml_test_2.toml"

CALL e%SetQuietMode(math%yes)

! Test 1: solver options and ILU preconditioner
BLOCK
  TYPE(LinSolverOpt_) :: obj
  INTEGER(I4B) :: lfil, mbloc
  REAL(DFP) :: droptol, permtol, alpha

  CALL obj%ImportFromToml(tomlName="iluSolver", filename=filename)

  CALL OK(obj%IsInitiated(), "ImportFromToml ilu isInit")
  CALL OK(obj%GetSolverName() .EQ. TypeSolverNameOpt%bicgstab, &
          "ImportFromToml ilu solverName")
  CALL OK(obj%GetMaxIter() .EQ. 300, "ImportFromToml ilu maxIter")
  CALL OK(ABS(obj%GetRelativeTolerance() - 1.0E-10_DFP) .LT. tol, &
          "ImportFromToml ilu rtol")
  CALL OK(obj%GetBicgstabEll() .EQ. 4, "ImportFromToml ilu bicgstab_ell")
  CALL OK(ABS(obj%GetSorOmega() - 1.5_DFP) .LT. tol, &
          "ImportFromToml ilu sor_omega")
  CALL OK(obj%GetPreconditionOption() .EQ. TypePrecondOpt%left, &
          "ImportFromToml ilu option")
  CALL OK(obj%GetPreconditionName() .EQ. TypePrecondOpt%ilu, &
          "ImportFromToml ilu name")

  CALL obj%GetParam(p_ilu_lfil=lfil, p_ilu_mbloc=mbloc, &
                    p_ilu_droptol=droptol, p_ilu_permtol=permtol, &
                    p_ilu_alpha=alpha)
  CALL OK(lfil .EQ. 9, "ImportFromToml ilu lfil")
  CALL OK(mbloc .EQ. 20, "ImportFromToml ilu mbloc")
  CALL OK(obj%GetIluFill() .EQ. 3, "ImportFromToml ilu fill")
  CALL OK(ABS(droptol - 0.001_DFP) .LT. tol, "ImportFromToml ilu droptol")
  CALL OK(ABS(permtol - 0.25_DFP) .LT. tol, "ImportFromToml ilu permtol")
  CALL OK(ABS(alpha - 0.8_DFP) .LT. tol, "ImportFromToml ilu alpha")

  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: hybrid preconditioner
BLOCK
  TYPE(LinSolverOpt_) :: obj
  CHARACTER(128) :: engine

  CALL obj%ImportFromToml(tomlName="hybridSolver", filename=filename)

  CALL obj%GetParam(engine=engine)
  CALL OK(TRIM(engine) .EQ. "LIS_OMP", "ImportFromToml hybrid engine")
  CALL OK(obj%GetPreconditionOption() .EQ. TypePrecondOpt%right, &
          "ImportFromToml hybrid option")
  CALL OK(obj%GetPreconditionName() .EQ. TypePrecondOpt%hybrid, &
          "ImportFromToml hybrid name")
  CALL OK(obj%GetHybridI() .EQ. TypeSolverNameOpt%gmres, &
          "ImportFromToml hybrid solver")
  CALL OK(obj%GetHybridMaxIter() .EQ. 12, "ImportFromToml hybrid maxIter")
  CALL OK(obj%GetHybridEll() .EQ. 3, "ImportFromToml hybrid ell")
  CALL OK(obj%GetHybridRestart() .EQ. 30, "ImportFromToml hybrid restart")
  CALL OK(ABS(obj%GetHybridTol() - 1.0E-4_DFP) .LT. tol, &
          "ImportFromToml hybrid tol")
  CALL OK(ABS(obj%GetHybridOmega() - 1.25_DFP) .LT. tol, &
          "ImportFromToml hybrid omega")

  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: ILUTP preconditioner, it has the same keys as ILU
BLOCK
  TYPE(LinSolverOpt_) :: obj
  INTEGER(I4B) :: lfil, mbloc
  REAL(DFP) :: droptol, permtol

  CALL obj%ImportFromToml(tomlName="ilutpSolver", filename=filename)

  CALL OK(obj%GetPreconditionName() .EQ. TypePrecondOpt%ilutp, &
          "ImportFromToml ilutp name")
  CALL obj%GetParam(p_ilu_lfil=lfil, p_ilu_mbloc=mbloc, &
                    p_ilu_droptol=droptol, p_ilu_permtol=permtol)
  CALL OK(lfil .EQ. 7 .AND. mbloc .EQ. 30, "ImportFromToml ilutp integers")
  CALL OK(ABS(droptol - 0.002_DFP) .LT. tol .AND. &
          ABS(permtol - 0.75_DFP) .LT. tol, "ImportFromToml ilutp reals")

  CALL obj%DEALLOCATE()
END BLOCK

END PROGRAM main
