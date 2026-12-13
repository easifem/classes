!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Get the nodes nearest to a point
!
! GetNearestNode uses the kdtree of the node coordinates. It
! initiates the kdtree if needed. With nn it returns the nn nearest
! nodes in no fixed order. InitiateKdtree and DeallocateKdtree build
! and free the kdtree.
!
! The mesh very_small_quad4_mesh.h5 is the unit square with nine
! nodes:
!
!   3 ---- 6 ---- 4
!   |      |      |
!   7 ---- 9 ---- 8
!   |      |      |
!   1 ---- 5 ---- 2

PROGRAM main
USE BaseType, ONLY: math => TypeMathOpt
USE ExceptionHandler_Class, ONLY: e
USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
  "./meshdata/very_small_quad4_mesh.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP
TYPE(HDF5File_) :: meshfile
TYPE(FEDomain_) :: obj

CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, group="")

! Test 1: nearest node, the kdtree is initiated by the method
BLOCK
  REAL(DFP) :: x(3)
  INTEGER(I4B) :: node
  CALL obj%GetNearestNode(qv=[0.1_DFP, 0.9_DFP], x=x, globalNode=node)
  CALL OK(node .EQ. 3_I4B, "nearest node to (0.1, 0.9)")
  CALL OK(ALL(ABS(x(1:2) - [0.0_DFP, 1.0_DFP]) .LT. tol), &
          "coordinates of node 3")
END BLOCK

! Test 2: nearest node after DeallocateKdtree and InitiateKdtree
BLOCK
  REAL(DFP) :: xn(3, 1)
  INTEGER(I4B) :: nodes(1)
  CALL obj%DeallocateKdtree()
  CALL obj%InitiateKdtree()
  CALL obj%GetNearestNode(qv=[0.9_DFP, 0.1_DFP], x=xn, &
                          globalNode=nodes, nn=1_I4B)
  CALL OK(nodes(1) .EQ. 2_I4B, "nearest node to (0.9, 0.1)")
END BLOCK

! Test 3: the two nearest nodes
BLOCK
  REAL(DFP) :: xn(3, 2)
  INTEGER(I4B) :: nodes(2)
  CALL obj%GetNearestNode(qv=[0.4_DFP, 0.05_DFP], x=xn, &
                          globalNode=nodes, nn=2_I4B)
  CALL OK(ANY(nodes .EQ. 5_I4B) .AND. ANY(nodes .EQ. 1_I4B), &
          "two nearest nodes to (0.4, 0.05)")
END BLOCK

CALL obj%DEALLOCATE()
CALL meshfile%DEALLOCATE()
END PROGRAM main
