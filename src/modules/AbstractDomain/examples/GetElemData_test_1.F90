!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the element data of an element
!
! GetElemData copies the element data of an element of the mesh of
! dimension nsd. GetElemDataPointer returns a pointer to it.
!
! The mesh very_small_quad4_mesh.h5 is the unit square: four
! Quadrangle4 elements, global numbers 13 to 16 and local numbers
! 1 to 4.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ElemData_Class, ONLY: ElemData_
USE ElemData_Class, ONLY: Elemdata_globalElemNum
USE ElemData_Class, ONLY: Elemdata_localElemNum
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "./meshdata/very_small_quad4_mesh.h5"
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

! Test 1: GetElemData copies the element data
BLOCK
  TYPE(ElemData_) :: elemdata
  CALL obj%GetElemData(elemdata=elemdata, globalElement=15_I4B)
  CALL OK(Elemdata_localElemNum(elemdata) .EQ. 3_I4B, "local number")
  CALL OK(Elemdata_globalElemNum(elemdata) .EQ. 15_I4B, &
          "global number")
END BLOCK

! Test 2: GetElemDataPointer
BLOCK
  TYPE(ElemData_), POINTER :: ptr
  ptr => obj%GetElemDataPointer(globalElement=16_I4B)
  CALL OK(Elemdata_globalElemNum(ptr) .EQ. 16_I4B, &
          "GetElemDataPointer")
  ptr => NULL()
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
