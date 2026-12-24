!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Testing GetNodeNum of MeshSelection_ for selection by box
!
! The mesh is the rectangle [0, 2] x [0, 1] with four quad4 elements.
! Nodes 1, 7, 2, 8, 3 are on y = 0 at x = 0, 0.5, 1, 1.5, 2.
! Nodes 4, 9, 5, 10, 6 are on y = 1 at the same x.
! Elements 18, 19 are left of x = 1, elements 20, 21 are right of it.
! Line elements 7, 8 are on y = 0 for x < 1, and line element 15 is on x = 0.

PROGRAM main
USE BaseType, ONLY: BoundingBox_
USE BaseType, ONLY: math => TypeMathOpt
USE BoundingBox_Method, ONLY: BoundingBox
USE ExceptionHandler_Class, ONLY: e
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE SortUtility, ONLY: Sort
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: filename = &
                           "./meshdata/very_small_quad4_mesh_two_region.h5"
TYPE(MeshSelection_) :: obj
TYPE(FEDomain_) :: dom
TYPE(HDF5File_) :: meshfile
INTEGER(I4B) :: ans(32), tsize

CALL e%SetQuietMode(math%yes)
CALL meshfile%Initiate(filename, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, '')

! Test 1: nodes inside the box and on its sides
BLOCK
  CALL obj%Initiate()
  CALL obj%Add(dim=2, box=[Box2D(0.0_DFP, 1.0_DFP, 0.0_DFP, 1.0_DFP)])
  CALL obj%Set()
  CALL Check(2, [1, 2, 4, 5, 7, 9], "left half")
END BLOCK

! Test 2: nodes in the box count, also without a full element
BLOCK
  CALL obj%Initiate()
  CALL obj%Add(dim=2, box=[Box2D(0.4_DFP, 0.6_DFP, 0.0_DFP, 0.5_DFP)])
  CALL obj%Set()
  CALL Check(2, [7], "one node")
END BLOCK

! Test 3: a flat box selects the nodes of a side with both ends
BLOCK
  CALL obj%Initiate()
  CALL obj%Add(dim=1, box=[Box2D(0.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP)])
  CALL obj%Set()
  CALL Check(1, [1, 2, 3, 7, 8], "side y = 0")
END BLOCK

! Test 3a: the ends stay in a flat box with limits that are not exact numbers.
! Node 7 is at x = 0.4999999999986921
BLOCK
  CALL obj%Initiate()
  CALL obj%Add(dim=1, box=[Box2D(0.4999999999986921_DFP, 1.0_DFP, &
                                 0.0_DFP, 0.0_DFP)])
  CALL obj%Set()
  CALL Check(1, [2, 7], "ends of a flat box")
END BLOCK

! Test 4: a node in two boxes is selected once
BLOCK
  CALL obj%Initiate()
  CALL obj%Add(dim=2, box=[Box2D(0.0_DFP, 1.0_DFP, 0.0_DFP, 0.0_DFP), &
                          Box2D(1.0_DFP, 2.0_DFP, 0.0_DFP, 0.0_DFP)])
  CALL obj%Set()
  CALL Check(2, [1, 2, 3, 7, 8], "overlapping boxes")
END BLOCK

! Test 5: nodeNum, box and all dimensions
BLOCK
  CALL obj%Initiate()
  CALL obj%Add(nodeNum=[10])
  CALL obj%Add(dim=0, box=[Box2D(0.0_DFP, 0.0_DFP, 0.0_DFP, 0.0_DFP)])
  CALL obj%Add(dim=1, box=[Box2D(0.0_DFP, 0.0_DFP, 0.0_DFP, 1.0_DFP)])
  CALL obj%Set()
  CALL Check(0, [1, 10], "point box and nodeNum")
  CALL Check(1, [1, 4, 10], "curve box and nodeNum")
  CALL OK(obj%GetTotalNodeNum(dom=dom) .EQ. 4, "all dim: total")
  CALL obj%GetNodeNum(dom=dom, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. 4, "all dim: size")
  CALL OK(ALL(Sort(ans(1:4)) .EQ. [1, 1, 4, 10]), "all dim: values")
END BLOCK

! Test 6: a box with no node
BLOCK
  CALL obj%Initiate()
  CALL obj%Add(dim=2, box=[Box2D(0.1_DFP, 0.2_DFP, 0.1_DFP, 0.2_DFP)])
  CALL obj%Set()
  CALL Check(2, [INTEGER(I4B) ::], "empty box")
END BLOCK


CALL obj%DEALLOCATE()
CALL dom%DEALLOCATE()
CALL meshfile%DEALLOCATE()

CONTAINS

!> Returns a 2D box
FUNCTION Box2D(xmin, xmax, ymin, ymax) RESULT(box)
  REAL(DFP), INTENT(IN) :: xmin, xmax, ymin, ymax
  TYPE(BoundingBox_) :: box
  box = BoundingBox(nsd=2_I4B, lim=[xmin, xmax, ymin, ymax, &
                                    0.0_DFP, 0.0_DFP])
END FUNCTION Box2D

!> Checks the total and the values of dimension dim
SUBROUTINE Check(dim, want, msg)
  INTEGER(I4B), INTENT(IN) :: dim, want(:)
  CHARACTER(*), INTENT(IN) :: msg

  CALL OK(obj%GetTotalNodeNum(dim=dim, dom=dom) .EQ. SIZE(want), &
          msg//": total")
  CALL obj%GetNodeNum(dim=dim, dom=dom, ans=ans, tsize=tsize)
  CALL OK(tsize .EQ. SIZE(want), msg//": size")
  IF (tsize .EQ. SIZE(want)) THEN
    CALL OK(ALL(Sort(ans(1:tsize)) .EQ. want), msg//": values")
  END IF
END SUBROUTINE Check
END PROGRAM main
