!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Convert between global and local node and element numbers
!
! GetLocalNodeNumber and GetGlobalNodeNumber convert node numbers.
! GetLocalElemNumber returns the local number of an element of the
! mesh of dimension nsd.
!
! The mesh very_small_quad4_mesh.h5 is the unit square: four
! Quadrangle4 elements (13 to 16, local 1 to 4) and nine nodes
! numbered 1 to 9, so local and global node numbers are equal.

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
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

! Test 1: GetLocalNodeNumber of one node and of a list
BLOCK
  CALL OK(obj%GetLocalNodeNumber(7_I4B) .EQ. 7_I4B, &
          "GetLocalNodeNumber")
  CALL OK(ALL(obj%GetLocalNodeNumber([2_I4B, 3_I4B]) .EQ. [2, 3]), &
          "GetLocalNodeNumber(:)")
END BLOCK

! Test 2: GetGlobalNodeNumber of one node and of a list
BLOCK
  CALL OK(obj%GetGlobalNodeNumber(7_I4B) .EQ. 7_I4B, &
          "GetGlobalNodeNumber")
  CALL OK(ALL(obj%GetGlobalNodeNumber([2_I4B, 3_I4B]) .EQ. [2, 3]), &
          "GetGlobalNodeNumber(:)")
END BLOCK

! Test 3: GetLocalElemNumber of one element and of a list
BLOCK
  CALL OK(obj%GetLocalElemNumber(15_I4B) .EQ. 3_I4B, &
          "GetLocalElemNumber")
  CALL OK(ALL(obj%GetLocalElemNumber([13_I4B, 16_I4B]) .EQ. [1, 4]), &
          "GetLocalElemNumber(:)")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
