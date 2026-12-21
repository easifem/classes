!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Initiate a domain from a HDF5 mesh file
!
! AbstractDomain_ is abstract, so the test uses FEDomain_. Initiate
! reads the meta data and one mesh per dimension.
!
! The mesh very_small_quad4_mesh.h5 is the unit square: four
! Quadrangle4 elements (13 to 16), eight Line2 elements (5 to 12) on
! the boundary curves, four Point elements (1 to 4), and nine nodes:
!
!   3 ---- 6 ---- 4
!   |  14  |  16  |
!   7 ---- 9 ---- 8
!   |  13  |  15  |
!   1 ---- 5 ---- 2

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

! Test 1: the domain is initiated, nsd and number of nodes
BLOCK
  CALL OK(obj%IsInitiated(), "IsInitiated")
  CALL OK(obj%GetNSD() .EQ. 2_I4B, "GetNSD")
  CALL OK(obj%GetTotalNodes() .EQ. 9_I4B, "GetTotalNodes")
END BLOCK

! Test 2: number of elements of each dimension
BLOCK
  CALL OK(obj%GetTotalElements() .EQ. 4_I4B, "surface elements")
  CALL OK(obj%GetTotalElements(dim=1_I4B) .EQ. 8_I4B, "curve elements")
  CALL OK(obj%GetTotalElements(dim=0_I4B) .EQ. 4_I4B, "point elements")
END BLOCK

! Test 3: number of entities of each dimension
BLOCK
  CALL OK(obj%GetTotalEntities(dim=2_I4B) .EQ. 1_I4B, "surface entities")
  CALL OK(obj%GetTotalEntities(dim=1_I4B) .EQ. 4_I4B, "curve entities")
  CALL OK(obj%GetTotalEntities(dim=0_I4B) .EQ. 4_I4B, "point entities")
  CALL OK(obj%GetTotalMesh(dim=1_I4B) .EQ. 4_I4B, "GetTotalMesh")
  CALL OK(obj%GetTotalEntities() .EQ. 1_I4B, "default dim is nsd")
  CALL OK(obj%GetTotalMesh() .EQ. 1_I4B, "GetTotalMesh, default dim")
END BLOCK

! Test 4: smallest and largest node and element numbers
BLOCK
  CALL OK(obj%GetMinNodeNumber() .EQ. 1_I4B, "GetMinNodeNumber")
  CALL OK(obj%GetMaxNodeNumber() .EQ. 9_I4B, "GetMaxNodeNumber")
  CALL OK(obj%GetMinElemNumber() .EQ. 1_I4B, "GetMinElemNumber")
  CALL OK(obj%GetMaxElemNumber() .EQ. 16_I4B, "GetMaxElemNumber")
END BLOCK

! Test 5: Initiate on an initiated domain starts again
BLOCK
  CALL obj%Initiate(hdf5=meshfile, group="")
  CALL OK(obj%GetTotalNodes() .EQ. 9_I4B, "Initiate again")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
