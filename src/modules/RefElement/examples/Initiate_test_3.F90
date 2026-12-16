!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: Testing Initiate when nsd is larger than the xi dimension

PROGRAM main
USE AbstractRefElement_Class, ONLY: AbstractRefElementPointer_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: ReferenceElement_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE RefLine_Class, ONLY: RefLine_
USE RefPoint_Class, ONLY: RefPoint_
USE RefTriangle_Class, ONLY: RefTriangle_
USE Test_Method, ONLY: OK
IMPLICIT NONE

CHARACTER(*), PARAMETER :: bc = "H1"
CHARACTER(*), PARAMETER :: bi = "LagrangeInterpolation"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

CALL e%SetQuietMode(math%yes)

! Test 1: a triangle in the x-z plane keeps its z coordinates
BLOCK
  TYPE(RefTriangle_) :: obj
  TYPE(ReferenceElement_) :: refelem
  REAL(DFP) :: x(3, 3)

  x = 0.0_DFP
  x(1, 2) = 1.0_DFP
  x(3, 3) = 1.0_DFP
  CALL obj%Initiate(nsd=3, xij=x)
  CALL OK(IsSame(obj%GetNodeCoord(), x), "triangle in 3D: all rows of xij")
  CALL OK(obj%GetNSD() .EQ. 3, "triangle in 3D: nsd is 3")
  CALL OK(obj%GetXidimension() .EQ. 2, "triangle in 3D: xidim is 2")

  ! the unit triangle, moved to the plane z = 1
  x = 0.0_DFP
  x(1, 2) = 1.0_DFP
  x(2, 3) = 1.0_DFP
  x(3, :) = 1.0_DFP
  CALL obj%Initiate(nsd=3, xij=x)
  CALL obj%GetParam(refelem=refelem)
  CALL OK(refelem%domainName .EQ. "GENERAL", &
          "triangle at z = 1: not the unit triangle")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 2: a vertical line in 2D keeps its y coordinates
BLOCK
  TYPE(RefLine_) :: obj
  REAL(DFP) :: x(2, 2)

  x(:, 1) = [2.0_DFP, 0.0_DFP]
  x(:, 2) = [2.0_DFP, 3.0_DFP]
  CALL obj%Initiate(nsd=2, xij=x)
  CALL OK(IsSame(obj%GetNodeCoord(), x), "line in 2D: all rows of xij")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 3: a point accepts xij with nsd rows, and stores 3 rows
BLOCK
  TYPE(RefPoint_) :: obj
  REAL(DFP) :: x(3, 1)

  x(:, 1) = [2.0_DFP, 3.0_DFP, 0.0_DFP]
  CALL obj%Initiate(nsd=2, xij=x(1:2, :))
  CALL OK(IsSame(obj%GetNodeCoord(), x), "point in 2D: 3 rows, z is 0")

  x(:, 1) = [2.0_DFP, 3.0_DFP, 4.0_DFP]
  CALL obj%Initiate(nsd=3, xij=x)
  CALL OK(IsSame(obj%GetNodeCoord(), x), "point in 3D: xij is kept")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 4: the coordinates from the basis also have nsd rows
BLOCK
  TYPE(RefTriangle_) :: obj
  TYPE(ReferenceElement_) :: refelem
  REAL(DFP) :: x(3, 3)

  x = 0.0_DFP
  x(1, 2) = 1.0_DFP
  x(2, 3) = 1.0_DFP
  CALL obj%Initiate(nsd=3, baseContinuity=bc, baseInterpolation=bi)
  CALL obj%GetParam(refelem=refelem)
  CALL OK(IsSame(obj%GetNodeCoord(), x), "basis in 3D: 3 rows, z is 0")
  CALL OK(refelem%domainName .EQ. "UNIT", "basis in 3D: unit triangle")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 5: the facets of a triangle in 3D keep their z coordinates
BLOCK
  TYPE(RefTriangle_) :: obj
  TYPE(AbstractRefElementPointer_), ALLOCATABLE :: facets(:)
  REAL(DFP) :: x(3, 3)
  INTEGER(I4B) :: ii

  x = 0.0_DFP
  x(1, 2) = 1.0_DFP
  x(3, 3) = 1.0_DFP
  CALL obj%Initiate(nsd=3, xij=x)
  CALL obj%GetFacetElements(facets)
  CALL OK(IsSame(facets(2)%ptr%GetNodeCoord(), x(:, 2:3)), &
          "triangle in 3D: edge 2 has nodes 2 and 3")

  DO ii = 1, SIZE(facets)
    CALL facets(ii)%ptr%DEALLOCATE()
    DEALLOCATE (facets(ii)%ptr)
  END DO
  CALL obj%DEALLOCATE()
END BLOCK

CONTAINS

! Returns true if a and b have the same shape and values
FUNCTION IsSame(a, b) RESULT(ans)
  REAL(DFP), INTENT(IN) :: a(:, :), b(:, :)
  LOGICAL :: ans

  ans = ALL(SHAPE(a) .EQ. SHAPE(b))
  IF (ans) ans = ALL(ABS(a - b) .LT. tol)
END FUNCTION IsSame

END PROGRAM main
