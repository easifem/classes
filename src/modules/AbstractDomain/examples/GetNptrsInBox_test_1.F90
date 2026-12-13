!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the nodes of the domain in a box
!
! GetNptrsInBox returns the nodes inside or on a box. GetNptrsInBox_
! writes them without allocation. With isStrict false it returns all
! nodes found by the kdtree search around the box, which contains at
! least the nodes in the box.
!
! The mesh very_small_quad4_mesh.h5 is the unit square. The box
! [-0.1, 0.6] x [-0.1, 0.6] contains the nodes 1, 5, 7 and 9:
!
!   3 ---- 6 ---- 4
!   |      |      |
!   7 ---- 9 ---- 8
!   |      |      |
!   1 ---- 5 ---- 2

PROGRAM main
USE BaseType, ONLY: BoundingBox_
USE BaseType, ONLY: math => TypeMathOpt
USE BoundingBox_Method, ONLY: BoundingBoxInitiate => Initiate
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE SortUtility, ONLY: Sort
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "./meshdata/very_small_quad4_mesh.h5"
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: obj
TYPE(BoundingBox_) :: box

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

CALL BoundingBoxInitiate(obj=box, nsd=3_I4B, &
                         lim=[-0.1_DFP, 0.6_DFP, -0.1_DFP, &
                              0.6_DFP, -0.1_DFP, 0.1_DFP])

! Test 1: GetNptrsInBox
BLOCK
  INTEGER(I4B), ALLOCATABLE :: nodes(:)
  CALL obj%GetNptrsInBox(box=box, nptrs=nodes)
  CALL OK(SIZE(nodes) .EQ. 4_I4B, "GetNptrsInBox size")
  CALL OK(ALL(Sort(nodes) .EQ. [1, 5, 7, 9]), "GetNptrsInBox nodes")
END BLOCK

! Test 2: GetNptrsInBox_ without allocation
BLOCK
  INTEGER(I4B) :: buf(20), tnodes
  CALL obj%GetNptrsInBox_(box=box, nptrs=buf, tnodes=tnodes)
  CALL OK(tnodes .EQ. 4_I4B, "GetNptrsInBox_ tnodes")
  CALL OK(ALL(Sort(buf(1:tnodes)) .EQ. [1, 5, 7, 9]), &
          "GetNptrsInBox_ nodes")
END BLOCK

! Test 3: isStrict false returns at least the nodes in the box
BLOCK
  INTEGER(I4B) :: buf(20), tnodes
  CALL obj%GetNptrsInBox_(box=box, nptrs=buf, tnodes=tnodes, &
                          isStrict=math%no)
  CALL OK(tnodes .GE. 4_I4B, "isStrict false: tnodes")
  CALL OK(ANY(buf(1:tnodes) .EQ. 9_I4B), "isStrict false: node 9")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
