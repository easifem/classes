!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Check if nodes and elements are present
!
! IsNodePresent checks a node of the domain. IsElementPresent and
! IsElementActive check an element of the mesh of dimension dim
! (default nsd).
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

! Test 1: IsNodePresent with global node numbers
BLOCK
  CALL OK(obj%IsNodePresent(1_I4B), "node 1")
  CALL OK(obj%IsNodePresent(9_I4B), "node 9")
  CALL OK(.NOT. obj%IsNodePresent(10_I4B), "node 10")
  CALL OK(.NOT. obj%IsNodePresent(0_I4B), "node 0")
END BLOCK

! Test 2: IsNodePresent with local node numbers
BLOCK
  CALL OK(obj%IsNodePresent(9_I4B, islocal=math%yes), "local node 9")
  CALL OK(.NOT. obj%IsNodePresent(10_I4B, islocal=math%yes), &
          "local node 10")
END BLOCK

! Test 3: IsElementPresent in the meshes of dimension 2 and 1
BLOCK
  CALL OK(obj%IsElementPresent(13_I4B), "element 13")
  CALL OK(.NOT. obj%IsElementPresent(5_I4B), "element 5 in nsd mesh")
  CALL OK(obj%IsElementPresent(5_I4B, dim=1_I4B), "element 5, dim=1")
END BLOCK

! Test 4: IsElementActive
BLOCK
  CALL OK(obj%IsElementActive(13_I4B), "element 13 is active")
  CALL OK(obj%IsElementActive(6_I4B, dim=1_I4B), &
          "element 6, dim=1, is active")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
