!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Import a linear solver from a TOML file
!
! AbstractLinSolver_ is abstract, so the test uses LinSolver_. The table
! [linSolver] of AbstractLinSolver_test.toml holds the options of
! LinSolverOpt_ and the key verbosity of AbstractLinSolver_.
!
! Test 1 reads the file by name (ImportFromToml2). Test 2 reads the
! table node (ImportFromToml1). Both give an initiated solver with the
! values of the file.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE LinSolver_Class, ONLY: LinSolver_
USE Test_Method, ONLY: OK
USE tomlf, ONLY: toml_get => get_value
USE tomlf, ONLY: toml_table
USE TomlUtility, ONLY: GetValue
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = "AbstractLinSolver_test.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(LinSolver_) :: obj

CALL e%SetQuietMode(math%yes)

! Test 1: ImportFromToml with a file name
BLOCK
  CALL obj%ImportFromToml(tomlName="linSolver", filename=tomlFileName)
  CALL CheckSolver("file")
END BLOCK

! Test 2: ImportFromToml with a table
BLOCK
  TYPE(toml_table), ALLOCATABLE :: table
  TYPE(toml_table), POINTER :: node
  INTEGER(I4B) :: origin, stat

  CALL obj%DEALLOCATE()
  CALL GetValue(table=table, filename=tomlFileName)
  node => NULL()
  CALL toml_get(table, "linSolver", node, origin=origin, &
                requested=math%no, stat=stat)
  CALL OK(ASSOCIATED(node), "table: linSolver found")
  CALL obj%ImportFromToml(table=node)
  CALL CheckSolver("table")
  node => NULL()
END BLOCK

CALL obj%DEALLOCATE()

CONTAINS

! Check the values read from [linSolver]
SUBROUTINE CheckSolver(label)
  CHARACTER(*), INTENT(IN) :: label

  INTEGER(I4B) :: maxIter, kss, ell
  REAL(DFP) :: atol, rtol
  CHARACTER(32) :: engine
  LOGICAL(LGT) :: relativeToRHS, initx

  CALL obj%GetParam(engine=engine, maxIter=maxIter, atol=atol, &
                    rtol=rtol, krylovSubspaceSize=kss, bicgstab_ell=ell, &
                    relativeToRHS=relativeToRHS, initx_zeros=initx)

  CALL OK(obj%IsInitiated(), label//": IsInitiated")
  CALL OK(TRIM(engine) .EQ. "NATIVE_SERIAL", label//": engine")
  CALL OK(maxIter .EQ. 1000, label//": maxIter")
  CALL OK(kss .EQ. 50, label//": krylovSubspaceSize")
  CALL OK(ell .EQ. 2, label//": bicgstab_ell")
  CALL OK(ABS(atol - 1.0E-8_DFP) .LT. tol, label//": atol")
  CALL OK(ABS(rtol - 1.0E-6_DFP) .LT. tol, label//": rtol")
  CALL OK(.NOT. relativeToRHS, label//": relativeToRHS")
  CALL OK(initx, label//": initx_zeros")
  CALL OK(obj%verbosity .EQ. 2, label//": verbosity")
END SUBROUTINE CheckSolver

END PROGRAM main
