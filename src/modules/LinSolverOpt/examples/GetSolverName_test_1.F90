!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing the getters of the solver options of LinSolverOpt
!
! Tests GetSolverName, GetPreconditionOption, GetPreconditionName,
! GetMaxIter, GetKrylovSubspaceSize, GetBicgstabEll, GetSorOmega,
! GetScale, GetRelativeTolerance, GetInitxZeros and GetRelativeToRHS.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypePrecondOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE LinSolverOpt_Class, ONLY: LinSolverOpt_
USE LinSolverOpt_Class, ONLY: scale_jacobi
USE LinSolverOpt_Class, ONLY: TypeLinSolverOpt
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: defaults of a new object
BLOCK
  CALL OK(obj%GetSolverName() .EQ. TypeSolverNameOpt%cg, &
          "GetSolverName default")
  CALL OK(obj%GetPreconditionOption() .EQ. TypePrecondOpt%NONE, &
          "GetPreconditionOption default")
  CALL OK(obj%GetPreconditionName() .EQ. TypePrecondOpt%NONE, &
          "GetPreconditionName default")
  CALL OK(obj%GetMaxIter() .EQ. TypeLinSolverOpt%maxIter, &
          "GetMaxIter default")
  CALL OK(obj%GetInitxZeros(), "GetInitxZeros default")
  CALL OK(.NOT. obj%GetRelativeToRHS(), "GetRelativeToRHS default")
END BLOCK

! Test 2: values set by Initiate
BLOCK
  CALL obj%Initiate( &
    engine="NATIVE_SERIAL", solverName=TypeSolverNameOpt%bicgstabl, &
    preconditionOption=TypePrecondOpt%right, &
    p_name=TypePrecondOpt%jacobi, maxIter=321, krylovSubspaceSize=40, &
    bicgstab_ell=6, sor_omega=1.3_DFP, &
    scale=scale_jacobi, rtol=1.0E-7_DFP, &
    initx_zeros=.FALSE., relativeToRHS=.TRUE.)

  CALL OK(obj%GetSolverName() .EQ. TypeSolverNameOpt%bicgstabl, &
          "GetSolverName")
  CALL OK(obj%GetPreconditionOption() .EQ. TypePrecondOpt%right, &
          "GetPreconditionOption")
  CALL OK(obj%GetPreconditionName() .EQ. TypePrecondOpt%jacobi, &
          "GetPreconditionName")
  CALL OK(obj%GetMaxIter() .EQ. 321, "GetMaxIter")
  CALL OK(obj%GetKrylovSubspaceSize() .EQ. 40, "GetKrylovSubspaceSize")
  CALL OK(obj%GetBicgstabEll() .EQ. 6, "GetBicgstabEll")
  CALL OK(ABS(obj%GetSorOmega() - 1.3_DFP) .LT. tol, "GetSorOmega")
  CALL OK(obj%GetScale() .EQ. scale_jacobi, "GetScale")
  CALL OK(ABS(obj%GetRelativeTolerance() - 1.0E-7_DFP) .LT. tol, &
          "GetRelativeTolerance")
  CALL OK(.NOT. obj%GetInitxZeros(), "GetInitxZeros")
  CALL OK(obj%GetRelativeToRHS(), "GetRelativeToRHS")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
