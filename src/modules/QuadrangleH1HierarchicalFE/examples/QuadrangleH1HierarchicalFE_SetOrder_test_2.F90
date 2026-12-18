!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: SetOrder of QuadrangleH1HierarchicalFE_ with direction orders
!
! The DOF count is the sum of the four facet orders plus (p - 1)(q - 1).
! Facets 1 and 3 run along x, facets 2 and 4 run along y.
! Test 1: anisoOrder sets the cell and the facets.
! Test 2: cellOrder alone also sets the facets.
! Test 3: cellOrder sets the cell and order sets the facets.
! Test 4: order sets the cell and faceOrder sets the facets.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: I4B
USE QuadrangleH1HierarchicalFE_Class, ONLY: &
  FE_ => QuadrangleH1HierarchicalFE_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(FE_) :: obj
TYPE(ElemShapeData_) :: shapes
TYPE(QuadraturePoint_) :: quad
INTEGER(I4B) :: cellOrder(3), faceOrder(3, 4), tsize, nrow, ncol

CALL e%SetQuietMode(math%yes)

CALL obj%Initiate(elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B, &
                  baseContinuity="H1", baseInterpolation="Hierarchical", &
                  cellOrder=[1_I4B], tcell=2_I4B, &
                  cellOrient=[1_I4B, 2_I4B, 3_I4B], &
                  faceOrder=RESHAPE([1_I4B], [1, 1]), &
                  faceOrient=RESHAPE([1_I4B], [1, 1]), tface=4_I4B, &
                  ipType=TypeInterpolationOpt%Equidistance, &
                  quadratureIsHomogeneous=.TRUE., quadratureIsOrder=.TRUE., &
                  quadratureOrder=[6_I4B])

! Test 1: order 2 in x and order 3 in y, 3 * 4 = 12 DOFs
BLOCK
  CALL obj%SetOrder(anisoOrder=[2_I4B, 3_I4B])
  CALL obj%opt%GetCellOrder(ans=cellOrder, tsize=tsize)
  CALL obj%opt%GetFaceOrder(ans=faceOrder, nrow=nrow, ncol=ncol)
  CALL OK(ALL(cellOrder(1:2) .EQ. [2_I4B, 3_I4B]), "anisoOrder: cell")
  CALL OK(ncol .EQ. 4_I4B, "anisoOrder: four facets")
  CALL OK(ALL(faceOrder(1, :) .EQ. [2_I4B, 3_I4B, 2_I4B, 3_I4B]), &
          "anisoOrder: facets")
  CALL OK(obj%opt%GetTotalDOF() .EQ. 12_I4B, "anisoOrder: DOF count")

  CALL obj%GetQuadraturePoints(quad)
  CALL obj%GetLocalElemShapeData(elemsd=shapes, quad=quad)
  CALL OK(shapes%nns .EQ. 12_I4B, "anisoOrder: number of functions")
END BLOCK

! Test 2: cellOrder alone, 4 * 3 = 12 DOFs
BLOCK
  CALL obj%SetOrder(cellOrder=[3_I4B, 2_I4B], tCell=2_I4B)
  CALL obj%opt%GetFaceOrder(ans=faceOrder, nrow=nrow, ncol=ncol)
  CALL OK(ALL(faceOrder(1, :) .EQ. [3_I4B, 2_I4B, 3_I4B, 2_I4B]), &
          "cellOrder: facets")
  CALL OK(obj%opt%GetTotalDOF() .EQ. 12_I4B, "cellOrder: DOF count")
END BLOCK

! Test 3: linear facets, (2 - 1) * (3 - 1) = 2 cell functions
BLOCK
  CALL obj%SetOrder(order=1_I4B, cellOrder=[2_I4B, 3_I4B], tCell=2_I4B)
  CALL obj%opt%GetCellOrder(ans=cellOrder, tsize=tsize)
  CALL OK(ALL(cellOrder(1:2) .EQ. [2_I4B, 3_I4B]), &
          "order and cellOrder: cell")
  CALL OK(obj%opt%GetTotalDOF() .EQ. 6_I4B, &
          "order and cellOrder: DOF count")
END BLOCK

! Test 4: quadratic cell, facet 1 is cubic and the others are linear
BLOCK
  faceOrder = 1_I4B
  faceOrder(:, 1) = 3_I4B
  CALL obj%SetOrder(order=2_I4B, faceOrder=faceOrder, tFace=4_I4B)
  faceOrder = 0_I4B
  CALL obj%opt%GetFaceOrder(ans=faceOrder, nrow=nrow, ncol=ncol)
  CALL OK(ALL(faceOrder(1, :) .EQ. [3_I4B, 1_I4B, 1_I4B, 1_I4B]), &
          "order and faceOrder: facets")
  CALL OK(obj%opt%GetTotalDOF() .EQ. 7_I4B, &
          "order and faceOrder: DOF count")
END BLOCK

CALL obj%DEALLOCATE()
END PROGRAM main
