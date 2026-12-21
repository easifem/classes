!> author: Shion Shimizu
! date: 2026-12-21
! summary: Read a Newtonian fluid model that Export wrote
!
! Import reads the datasets name and dynamicViscosity of the group,
! which Export writes. The model is initiated afterwards. An initiated
! model is deallocated first.
!
! A group without these datasets is a user error. A debug build raises
! one error and returns. A release build does not check it, so the test
! runs that case only in a debug build.
!
! The tests check:
!
! - name, dynamic viscosity and the init flag after the import,
! - the data of an initiated model is replaced, without an error,
! - (debug) a group without the datasets gives one error.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_ERROR
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE NewtonianFluidModel_Class, ONLY: NewtonianFluidModel_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "Import_test_1.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-14_DFP
TYPE(NewtonianFluidModel_) :: obj, obj2
TYPE(HDF5File_) :: hdf5
INTEGER(I4B) :: nerr

CALL e%SetQuietMode(math%yes)
CALL e%SetStopOnError(math%no)

CALL obj%SetName("water")
CALL obj%SetParam(dynamicViscosity=1.0E-3_DFP)
CALL obj%SetIsInitiated(math%yes)

CALL hdf5%Initiate(filename=filename, mode="NEW")
CALL hdf5%OPEN()
CALL obj%Export(hdf5=hdf5, group="/fluid")
CALL hdf5%DEALLOCATE()

! obj2 is initiated with other data before the import
CALL obj2%SetName("oil")
CALL obj2%SetParam(dynamicViscosity=0.1_DFP)
CALL obj2%SetIsInitiated(math%yes)

nerr = e%GetCounter(EXCEPTION_ERROR)
CALL hdf5%Initiate(filename=filename, mode="READ")
CALL hdf5%OPEN()
CALL obj2%IMPORT(hdf5=hdf5, group="/fluid")

! Test 1: name, dynamic viscosity and the init flag
CALL OK(obj2%GetName() .EQ. "water", "Import: name")
CALL OK(ABS(obj2%GetDynamicViscosity() - 1.0E-3_DFP) .LT. tol, &
        "Import: dynamicViscosity")
CALL OK(obj2%IsInitiated(), "Import: initiated")
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr, "Import: no error")

#ifdef DEBUG_VER
! Test 2: a group without the datasets is a user error
CALL obj2%IMPORT(hdf5=hdf5, group="/none")
CALL OK(e%GetCounter(EXCEPTION_ERROR) .EQ. nerr + 1, &
        "missing group: one error")
#endif

CALL hdf5%DEALLOCATE(delete=.TRUE.)
CALL e%SetStopOnError(math%yes)
CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()
END PROGRAM main
