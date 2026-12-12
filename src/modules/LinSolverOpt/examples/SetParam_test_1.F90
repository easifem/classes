!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing SetParam method of LinSolverOpt class
!
! SetParam sets only the options that are given.
! GetParam reads them back.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE LinSolverOpt_Class, ONLY: TypeLinSolverOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%SetParam( &
  isInitiated=.TRUE., engine="LIS_OMP", &
  solverName=TypeSolverNameOpt%bicgstabl, bicgstab_ell=3, &
  globalNumRow=100, globalNumColumn=100, localNumRow=50, &
  localNumColumn=60, sor_omega=1.4_DFP, p_name=TypePrecondOpt%ssor, &
  p_ssor_omega=0.8_DFP, p_ilu_lfil=11, p_ilu_droptol=0.01_DFP, &
  p_hybrid_restart=20, p_adds=.FALSE.)

! Test 1: isInitiated is stored
BLOCK
  CALL OK(obj%IsInitiated(), "SetParam isInitiated")
END BLOCK

! Test 2: given options are stored
BLOCK
  CHARACTER(128) :: engine
  INTEGER(I4B) :: globalNumRow, globalNumColumn
  INTEGER(I4B) :: localNumRow, localNumColumn, p_ilu_lfil
  REAL(DFP) :: p_ilu_droptol
  LOGICAL(LGT) :: p_adds

  CALL obj%GetParam( &
    engine=engine, globalNumRow=globalNumRow, &
    globalNumColumn=globalNumColumn, localNumRow=localNumRow, &
    localNumColumn=localNumColumn, p_ilu_lfil=p_ilu_lfil, &
    p_ilu_droptol=p_ilu_droptol, p_adds=p_adds)

  CALL OK(TRIM(engine) .EQ. "LIS_OMP", "SetParam engine")
  CALL OK(obj%GetSolverName() .EQ. TypeSolverNameOpt%bicgstabl, &
          "SetParam solverName")
  CALL OK(obj%GetBicgstabEll() .EQ. 3, "SetParam bicgstab_ell")
  CALL OK(globalNumRow .EQ. 100 .AND. globalNumColumn .EQ. 100, &
          "SetParam global size")
  CALL OK(localNumRow .EQ. 50 .AND. localNumColumn .EQ. 60, &
          "SetParam local size")
  CALL OK(ABS(obj%GetSorOmega() - 1.4_DFP) .LT. tol, "SetParam sor_omega")
  CALL OK(obj%GetPreconditionName() .EQ. TypePrecondOpt%ssor, &
          "SetParam p_name")
  CALL OK(ABS(obj%GetSsorOmega() - 0.8_DFP) .LT. tol, &
          "SetParam p_ssor_omega")
  CALL OK(p_ilu_lfil .EQ. 11, "SetParam p_ilu_lfil")
  CALL OK(ABS(p_ilu_droptol - 0.01_DFP) .LT. tol, "SetParam p_ilu_droptol")
  CALL OK(obj%GetHybridRestart() .EQ. 20, "SetParam p_hybrid_restart")
  CALL OK(.NOT. p_adds, "SetParam p_adds")
END BLOCK

! Test 3: options not given are unchanged
BLOCK
  CALL OK(obj%GetMaxIter() .EQ. TypeLinSolverOpt%maxIter, &
          "SetParam keeps maxIter")
  CALL OK(obj%GetRelativeTolerance() .EQ. TypeLinSolverOpt%rtol, &
          "SetParam keeps rtol")
  CALL OK(obj%GetIluFill() .EQ. TypeLinSolverOpt%ilu_fill, &
          "SetParam keeps p_ilu_fill")
END BLOCK

! Test 4: a second call changes only its own options
BLOCK
  CALL obj%SetParam(maxIter=77)
  CALL OK(obj%GetMaxIter() .EQ. 77, "SetParam second call maxIter")
  CALL OK(obj%GetBicgstabEll() .EQ. 3, &
          "SetParam second call keeps bicgstab_ell")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
