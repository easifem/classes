!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Export a Newtonian fluid model to an HDF5 file
!
! Export writes two datasets in the group: `name` (string) and
! `dynamicViscosity` (real). The model must be initiated and the file
! open for writing. The test reads both datasets back.
!
! The tests check that:
!
! - the name is written,
! - the dynamic viscosity is written.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE HDF5File_Class, ONLY: HDF5File_
USE NewtonianFluidModel_Class, ONLY: NewtonianFluidModel_
USE String_Class, ONLY: String
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Export_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(NewtonianFluidModel_) :: obj
TYPE(HDF5File_) :: hdf5
TYPE(String) :: name
REAL(DFP) :: mu

CALL e%SetQuietMode(math%yes)

CALL obj%SetName("water")
CALL obj%SetParam(dynamicViscosity=1.0E-3_DFP)
CALL obj%SetIsInitiated(math%yes)

CALL hdf5%Initiate(filename=filename, mode="NEW")
CALL hdf5%OPEN()
CALL obj%Export(hdf5=hdf5, group="/fluid")
CALL hdf5%DEALLOCATE()

CALL hdf5%Initiate(filename=filename, mode="READ")
CALL hdf5%OPEN()
CALL hdf5%READ(dsetname="/fluid/name", vals=name)
CALL hdf5%READ(dsetname="/fluid/dynamicViscosity", vals=mu)

! Test 1: the name is written
BLOCK
  CALL OK(name%chars() .EQ. "water", "name written")
END BLOCK

! Test 2: the dynamic viscosity is written
BLOCK
  CALL OK(ABS(mu - 1.0E-3_DFP) .LT. tol, "dynamicViscosity written")
END BLOCK

CALL hdf5%DEALLOCATE(delete=.TRUE.)
CALL obj%DEALLOCATE()
END PROGRAM main
