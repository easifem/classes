!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Testing Deallocate method of LinSolverOpt class
!
! Deallocate marks the object not initiated and resets the main
! solver options to their defaults.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeConvergenceOpt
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

TYPE(LinSolverOpt_) :: obj

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate( &
  engine="LIS_OMP", solverName=TypeSolverNameOpt%gmres, &
  preconditionOption=TypePrecondOpt%right, maxIter=10, &
  atol=1.0_DFP, rtol=2.0_DFP, convergenceIn=TypeConvergenceOpt%sol, &
  convergenceType=TypeConvergenceOpt%absolute, relativeToRHS=.TRUE., &
  krylovSubspaceSize=3, scale=1)
CALL obj%SetParam(globalNumRow=5, globalNumColumn=6, localNumRow=7, &
                  localNumColumn=8)

CALL obj%DEALLOCATE()

! Test 1: object is not initiated
BLOCK
  CALL OK(.NOT. obj%IsInitiated(), "Deallocate resets isInit")
END BLOCK

! Test 2: main solver options are reset
BLOCK
  CHARACTER(128) :: engine
  INTEGER(I4B) :: convergenceIn, convergenceType
  INTEGER(I4B) :: globalNumRow, globalNumColumn
  INTEGER(I4B) :: localNumRow, localNumColumn
  REAL(DFP) :: atol
  LOGICAL(LGT) :: relativeToRHS

  CALL obj%GetParam( &
    engine=engine, convergenceIn=convergenceIn, &
    convergenceType=convergenceType, atol=atol, &
    relativeToRHS=relativeToRHS, globalNumRow=globalNumRow, &
    globalNumColumn=globalNumColumn, localNumRow=localNumRow, &
    localNumColumn=localNumColumn)

  CALL OK(engine .EQ. TypeLinSolverOpt%engine, "Deallocate engine")
  CALL OK(obj%GetSolverName() .EQ. TypeLinSolverOpt%solverName, &
          "Deallocate solverName")
  CALL OK(obj%GetPreconditionOption() .EQ. &
          TypeLinSolverOpt%preconditionOption, &
          "Deallocate preconditionOption")
  CALL OK(obj%GetMaxIter() .EQ. TypeLinSolverOpt%maxIter, &
          "Deallocate maxIter")
  CALL OK(atol .EQ. TypeLinSolverOpt%atol, "Deallocate atol")
  CALL OK(obj%GetRelativeTolerance() .EQ. TypeLinSolverOpt%rtol, &
          "Deallocate rtol")
  CALL OK(convergenceIn .EQ. TypeLinSolverOpt%convergenceIn, &
          "Deallocate convergenceIn")
  CALL OK(convergenceType .EQ. TypeLinSolverOpt%convergenceType, &
          "Deallocate convergenceType")
  CALL OK(relativeToRHS .EQV. TypeLinSolverOpt%relativeToRHS, &
          "Deallocate relativeToRHS")
  CALL OK(obj%GetKrylovSubspaceSize() .EQ. &
          TypeLinSolverOpt%krylovSubspaceSize, &
          "Deallocate krylovSubspaceSize")
  CALL OK(obj%GetScale() .EQ. TypeLinSolverOpt%scale, "Deallocate scale")
  CALL OK(globalNumRow .EQ. 0 .AND. globalNumColumn .EQ. 0, &
          "Deallocate global size")
  CALL OK(localNumRow .EQ. 0 .AND. localNumColumn .EQ. 0, &
          "Deallocate local size")
END BLOCK

END PROGRAM main
