!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Testing GetElemNumInBox_ and GetNodeNumInBox_
!
! The mesh very_small_quad4_mesh.h5 is the unit square with four
! Quadrangle4 elements (global numbers 13 to 16) and nine nodes:
!
!   3 ---- 6 ---- 4
!   |  14  |  16  |
!   7 ---- 9 ---- 8
!   |  13  |  15  |
!   1 ---- 5 ---- 2

PROGRAM main
USE BaseType, ONLY: BoundingBox_
USE BaseType, ONLY: math => TypeMathOpt
USE BoundingBox_Method, ONLY: BoundingBox
USE ExceptionHandler_Class, ONLY: e
USE FEMesh_Class, ONLY: FEMesh_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE SortUtility, ONLY: Sort
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = "./meshdata/very_small_quad4_mesh.h5"
INTEGER(I4B), PARAMETER :: none(0) = [INTEGER(I4B) ::]
TYPE(FEMesh_) :: obj
TYPE(HDF5File_) :: meshfile
TYPE(BoundingBox_), ALLOCATABLE :: box(:)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=filename, mode="READ")
CALL meshfile%OPEN()
CALL obj%Initiate(hdf5=meshfile, dim=2)
CALL meshfile%DEALLOCATE()

! Test 1: box is not allocated
CALL Check(none, none, "not allocated")

! Test 2: box is absent
CALL obj%GetNodeNumInBox_(tsize=tsize)
CALL OK(tsize .EQ. 0, "absent: nodes")
CALL obj%GetElemNumInBox_(tsize=tsize)
CALL OK(tsize .EQ. 0, "absent: elements")

! Test 3: element 13 has all nodes in the box. The elements 14, 15 and 16
! have only some nodes in the box, so they are not selected
box = [Box2D(0.0_DFP, 0.6_DFP, 0.0_DFP, 0.6_DFP)]
CALL Check([1, 5, 7, 9], [13], "one element")

! Test 4: nodes, but no element
box = [Box2D(0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP)]
CALL Check([1, 2, 5], none, "flat box")

! Test 5: overlapping boxes, each node and element is written once
box = [Box2D(0.0_DFP, 0.6_DFP, 0.0_DFP, 1.0_DFP), &
       Box2D(0.0_DFP, 1.0_DFP, 0.0_DFP, 0.6_DFP)]
CALL Check([1, 2, 3, 5, 6, 7, 8, 9], [13, 14, 15], "two boxes")

! Test 6: no nodes
box = [Box2D(2.0_DFP, 3.0_DFP, 2.0_DFP, 3.0_DFP)]
CALL Check(none, none, "box outside the mesh")

CALL obj%DEALLOCATE()

CONTAINS

FUNCTION Box2D(xmin, xmax, ymin, ymax) RESULT(ans)
  REAL(DFP), INTENT(IN) :: xmin, xmax, ymin, ymax
  TYPE(BoundingBox_) :: ans
  ans = BoundingBox(nsd=2_I4B, lim=[xmin, xmax, ymin, ymax, &
                                    0.0_DFP, 0.0_DFP])
END FUNCTION Box2D

SUBROUTINE Check(nodes, elems, msg)
  INTEGER(I4B), INTENT(IN) :: nodes(:), elems(:)
  CHARACTER(*), INTENT(IN) :: msg
  INTEGER(I4B) :: ans(9), n

  CALL obj%GetNodeNumInBox_(box=box, tsize=n)
  CALL OK(n .EQ. SIZE(nodes), msg//": count nodes")
  CALL obj%GetNodeNumInBox_(box=box, ans=ans, tsize=n)
  CALL OK(n .EQ. SIZE(nodes), msg//": total nodes")
  IF (n .EQ. SIZE(nodes)) THEN
    CALL OK(ALL(Sort(ans(1:n)) .EQ. nodes), msg//": nodes")
  END IF

  CALL obj%GetElemNumInBox_(box=box, tsize=n)
  CALL OK(n .EQ. SIZE(elems), msg//": count elements")
  CALL obj%GetElemNumInBox_(box=box, ans=ans, tsize=n)
  CALL OK(n .EQ. SIZE(elems), msg//": total elements")
  IF (n .EQ. SIZE(elems)) THEN
    CALL OK(ALL(Sort(ans(1:n)) .EQ. elems), msg//": elements")
  END IF
END SUBROUTINE Check

END PROGRAM main
