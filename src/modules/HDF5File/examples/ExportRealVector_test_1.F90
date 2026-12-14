!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Export and import a RealVector_
!
! ExportRealVector writes group/IntR0/tDimension and group/RealR1/val.
! ImportRealVector reads them back.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE BaseType, ONLY: RealVector_
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_DEBUG
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: DFP
  USE HDF5File_Class, ONLY: HDF5File_
  USE HDF5FileUtility, ONLY: ExportRealVector
  USE HDF5FileUtility, ONLY: ImportRealVector
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  CHARACTER(*), PARAMETER :: filename = "ExportRealVector_test_1.h5"
  REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
  TYPE(HDF5File_) :: obj
  TYPE(RealVector_) :: vec, vec2

  CALL e%SetQuietMode(EXCEPTION_DEBUG, math%yes)
  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  vec%val = [1.0_DFP, 2.0_DFP, 3.5_DFP]

  CALL obj%Initiate(filename=filename, mode="NEW")
  CALL obj%OPEN()
  CALL ExportRealVector(obj=vec, hdf5=obj, group="/vec")
  CALL obj%DEALLOCATE()

  CALL obj%Initiate(filename=filename, mode="READ")
  CALL obj%OPEN()

  ! Test 1: the data layout in the file
  BLOCK
    CALL OK(obj%PathExists("/vec/IntR0/tDimension") .AND. &
            obj%PathExists("/vec/RealR1/val"), "ExportRealVector: layout")
  END BLOCK

  ! Test 2: import gives the same vector
  BLOCK
    CALL ImportRealVector(obj=vec2, hdf5=obj, group="/vec")
    CALL OK(vec2%tDimension .EQ. 1, "ImportRealVector: tDimension")
    CALL OK(ALL(ABS(vec2%val - vec%val) .LT. tol), &
            "ImportRealVector: values")
  END BLOCK

  CALL obj%DEALLOCATE()
END PROGRAM main
