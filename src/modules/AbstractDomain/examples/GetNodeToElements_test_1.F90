!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the elements around nodes
!
! GetNodeToElements returns the elements of the mesh of dimension nsd
! around one node or a list of nodes. GetNodeToElements_ writes them
! without allocation.
!
! The mesh very_small_quad4_mesh.h5 is the unit square: four
! Quadrangle4 elements (13 to 16) and nine nodes:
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

! Test 1: elements around one node
BLOCK
  INTEGER(I4B), ALLOCATABLE :: elems(:)
  elems = obj%GetNodeToElements(globalNode=9_I4B)
  CALL OK(ALL(elems .EQ. [13, 14, 15, 16]), "node 9")
  elems = obj%GetNodeToElements(globalNode=4_I4B)
  CALL OK(ALL(elems .EQ. [16]), "corner node 4")
END BLOCK

! Test 2: elements around a list of nodes, sorted and unique
BLOCK
  INTEGER(I4B), ALLOCATABLE :: elems(:)
  elems = obj%GetNodeToElements(globalNode=[1_I4B, 2_I4B])
  CALL OK(ALL(elems .EQ. [13, 15]), "nodes 1 and 2")
END BLOCK

! Test 3: GetNodeToElements_ without allocation
BLOCK
  INTEGER(I4B) :: buf(10), tsize
  CALL obj%GetNodeToElements_(ans=buf, tsize=tsize, globalNode=5_I4B)
  CALL OK(tsize .EQ. 2_I4B, "GetNodeToElements_ tsize")
  CALL OK(ALL(buf(1:tsize) .EQ. [13, 15]), "GetNodeToElements_")
END BLOCK

! Test 4: GetNodeToElements_ of a list of nodes without allocation
BLOCK
  INTEGER(I4B) :: buf(10), tsize
  CALL obj%GetNodeToElements_(ans=buf, tsize=tsize, &
                              globalNode=[3_I4B, 4_I4B])
  CALL OK(tsize .EQ. 2_I4B, "GetNodeToElements_(:) tsize")
  CALL OK(ALL(buf(1:tsize) .EQ. [14, 16]), "GetNodeToElements_(:)")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
