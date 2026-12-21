!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: Write a linear solver to an HDF5 file and read it back
!
! AbstractLinSolver_ is abstract, so the test uses LinSolver_. Export
! writes the options and the verbosity, Import reads them into another
! solver and initiates it.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: TypeSolverNameOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE LinSolver_Class, ONLY: LinSolver_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Export_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(LinSolver_) :: obj, obj2
TYPE(HDF5File_) :: hdf5

CALL e%SetQuietMode(math%yes)

CALL obj%SetParam(solverName=TypeSolverNameOpt%GMRES, maxIter=250, &
                  rtol=1.0E-7_DFP, krylovSubspaceSize=30, verbosity=3)
CALL obj%Initiate()

CALL hdf5%Initiate(filename=filename, MODE="NEW")
CALL hdf5%OPEN()
CALL obj%Export(hdf5=hdf5, group="/solver")
CALL hdf5%DEALLOCATE()

! this value must disappear, the file has none for ierr
CALL obj2%SetParam(ierr=5, maxIter=1)

CALL hdf5%Initiate(filename=filename, MODE="READ")
CALL hdf5%OPEN()

! Test 1: the options and the verbosity
BLOCK
  INTEGER(I4B) :: solverName, maxIter, kss, verbosity, ierr
  REAL(DFP) :: rtol

  CALL obj2%IMPORT(hdf5=hdf5, group="/solver")
  CALL obj2%GetParam(solverName=solverName, maxIter=maxIter, rtol=rtol, &
                     krylovSubspaceSize=kss, verbosity=verbosity, &
                     ierr=ierr)

  CALL OK(obj2%IsInitiated(), "Import: IsInitiated")
  CALL OK(solverName .EQ. TypeSolverNameOpt%GMRES, "Import: solverName")
  CALL OK(maxIter .EQ. 250, "Import: maxIter")
  CALL OK(ABS(rtol - 1.0E-7_DFP) .LT. tol, "Import: rtol")
  CALL OK(kss .EQ. 30, "Import: krylovSubspaceSize")
  CALL OK(verbosity .EQ. 3, "Import: verbosity")
  CALL OK(ierr .EQ. 0, "Import: ierr = 0")
END BLOCK

CALL hdf5%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()
END PROGRAM main
