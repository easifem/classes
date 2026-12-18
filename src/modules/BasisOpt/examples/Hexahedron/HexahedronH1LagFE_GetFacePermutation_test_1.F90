!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: Interior nodes of a hexahedron face in cell order
!
! On each face, every interior function of the face quadrangle is the
! trace of exactly one cell function, that of the interior node of the
! face at the same point. The cell lists the interior nodes of face f in
! one block, after the 8 vertices, the 12 edges and the faces before f.
! The test finds the cell function of each interior face function m. If
! it is interior node k of the block, then ans(k) must be m. It also
! checks the number of interior nodes, (a - 1)(b - 1).
!
! It runs with the orders (2, 2, 2), (3, 3, 3), (4, 4, 4) and
! (2, 3, 4). From order 4 on, the quadrangle has interior nodes inside
! its interior, in a nested VEFC order.

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

CALL CheckFaces([2, 2, 2])
CALL CheckFaces([3, 3, 3])
CALL CheckFaces([4, 4, 4])
CALL CheckFaces([2, 3, 4])

CONTAINS

SUBROUTINE CheckFaces(ord)
  INTEGER(I4B), INTENT(IN) :: ord(3)
  REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
  INTEGER(I4B), PARAMETER :: faceAxis(2, 6) = RESHAPE( &
                             [2, 1, 1, 2, 3, 2, 2, 3, 1, 3, 1, 3], [2, 6])
  INTEGER(I4B), PARAMETER :: edgeAxis(12) = [1, 2, 3, 2, 3, 1, 3, 3, 1, &
                                             2, 2, 1]
  TYPE(BasisOpt_) :: obj
  TYPE(ElemShapeData_) :: shapes, facets
  TYPE(QuadraturePoint_) :: quad, facetQuad
  INTEGER(I4B) :: iface, n, n0, offset, a, b, m, k, ii, nmatch, imatch, &
                  tsize, perm(9)
  LOGICAL :: isCount, isMatch
  CHARACTER(:), ALLOCATABLE :: msg

  msg = "orders "//ToString(ord(1))//ToString(ord(2))//ToString(ord(3))// &
        ": "

  CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    anisoOrder=ord, &
                    ipType=TypeInterpolationOpt%Equidistance, &
                    quadratureIsHomogeneous=math%yes, &
                    quadratureIsOrder=math%yes, quadratureOrder=[9_I4B])

  isCount = .TRUE.
  isMatch = .TRUE.

  ! The face blocks start after the vertices and the edges
  offset = 8 + SUM(ord(edgeAxis) - 1)

  DO iface = 1, 6
    a = ord(faceAxis(1, iface))
    b = ord(faceAxis(2, iface))

    CALL obj%HexahedronH1LagFE_GetFacePermutation( &
      localFaceNumber=iface, ans=perm, tsize=tsize)
    isCount = isCount .AND. (tsize .EQ. (a - 1) * (b - 1))

    CALL obj%Hexahedron_GetFacetQuadraturePoints( &
      quad=quad, facetQuad=facetQuad, localFaceNumber=iface)
    CALL obj%HexahedronH1LagFE_GetLocalFacetElemShapeData( &
      elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
      localFaceNumber=iface)
    n = facets%nips

    ! Interior functions of the quadrangle come after 2 (a + b) others
    n0 = 2 * (a + b)
    DO m = 1, tsize
      nmatch = 0
      imatch = 0
      DO ii = 1, shapes%nns
        IF (ALL(ABS(shapes%N(ii, 1:n) - facets%N(n0 + m, 1:n)) &
                .LT. tol)) THEN
          nmatch = nmatch + 1
          imatch = ii
        END IF
      END DO
      k = imatch - offset
      isMatch = isMatch .AND. (nmatch .EQ. 1) .AND. (k .GE. 1) .AND. &
                (k .LE. tsize)
      IF (isMatch) isMatch = perm(k) .EQ. m
    END DO

    offset = offset + tsize
  END DO

  CALL OK(isCount, msg//"number of interior nodes of each face")
  CALL OK(isMatch, msg//"interior node k of the cell block is ans(k)")

  CALL obj%DEALLOCATE()
END SUBROUTINE CheckFaces

END PROGRAM main
