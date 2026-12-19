!> author: Vikas Sharma, Ph. D.
! date: 2026-12-18
! summary: Face shapes of a hexahedron and the cell functions on the face
!
! On each face, the quadrangle functions of the face are the traces of
! the cell functions whose nodes lie on the face. The test checks:
!
! - the face has (a + 1)(b + 1) functions, with a and b the orders of
!   the two cell directions the face spans;
! - each face function equals exactly one cell function at the face
!   points, and face vertex k matches cell vertex faceCon(k);
! - the four cell vertex functions off the face are zero on it;
! - the face functions add up to 1.
!
! It runs with order 3 and with the orders (1, 2, 3).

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
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE Test_Method, ONLY: OK
IMPLICIT NONE

CALL e%SetQuietMode(math%yes)

CALL CheckFaces([3, 3, 3])
CALL CheckFaces([1, 2, 3])

CONTAINS

SUBROUTINE CheckFaces(ord)
  INTEGER(I4B), INTENT(IN) :: ord(3)
  REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
  INTEGER(I4B), PARAMETER :: faceAxis(2, 6) = RESHAPE( &
                             [2, 1, 1, 2, 3, 2, 2, 3, 1, 3, 1, 3], [2, 6])
  TYPE(BasisOpt_) :: obj
  TYPE(ElemShapeData_) :: shapes, facets
  TYPE(QuadraturePoint_) :: quad, facetQuad
  INTEGER(I4B) :: faceCon(4, 6), iface, n, nns, k, ii, nmatch, imatch, &
                  others(4)
  LOGICAL :: isCount, isMatch, isVertex, isOff, isUnity
  CHARACTER(:), ALLOCATABLE :: msg

  msg = "orders "//ToString(ord(1))//ToString(ord(2))//ToString(ord(3))// &
        ": "

  CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    anisoOrder=ord, &
                    ipType=TypeInterpolationOpt%Equidistance, &
                    quadratureIsHomogeneous=math%yes, &
                    quadratureIsOrder=math%yes, quadratureOrder=[7_I4B])

  faceCon = FacetConnectivity_Hexahedron(baseInterpol="LAGRANGE", &
                                         baseContinuity="H1")

  isCount = .TRUE.
  isMatch = .TRUE.
  isVertex = .TRUE.
  isOff = .TRUE.
  isUnity = .TRUE.

  DO iface = 1, 6
    CALL obj%Hexahedron_GetFacetQuadraturePoints( &
      quad=quad, facetQuad=facetQuad, localFaceNumber=iface)
    CALL obj%HexahedronH1LagFE_GetLocalFacetElemShapeData( &
      elemsd=shapes, facetElemsd=facets, quad=quad, facetQuad=facetQuad, &
      localFaceNumber=iface)
    n = facets%nips
    nns = shapes%nns

    isCount = isCount .AND. (facets%nns .EQ. &
                             (ord(faceAxis(1, iface)) + 1) &
                             * (ord(faceAxis(2, iface)) + 1))
    isUnity = isUnity .AND. ALL(ABS(SUM(facets%N(1:facets%nns, 1:n), &
                                        DIM=1) - 1.0_DFP) .LT. tol)

    DO k = 1, facets%nns
      nmatch = 0
      imatch = 0
      DO ii = 1, nns
        IF (ALL(ABS(shapes%N(ii, 1:n) - facets%N(k, 1:n)) .LT. tol)) THEN
          nmatch = nmatch + 1
          imatch = ii
        END IF
      END DO
      isMatch = isMatch .AND. (nmatch .EQ. 1)
      IF (k .LE. 4) isVertex = isVertex .AND. &
                               (imatch .EQ. faceCon(k, iface))
    END DO

    others = PACK([1, 2, 3, 4, 5, 6, 7, 8], &
                  [(ALL(faceCon(:, iface) .NE. ii), ii=1, 8)])
    isOff = isOff .AND. ALL(ABS(shapes%N(others, 1:n)) .LT. tol)
  END DO

  CALL OK(isCount, msg//"number of face functions")
  CALL OK(isUnity, msg//"face functions add up to 1")
  CALL OK(isMatch, msg//"each face function is one cell function")
  CALL OK(isVertex, msg//"face vertex k is cell vertex faceCon(k)")
  CALL OK(isOff, msg//"vertex functions off the face are zero on it")

  CALL obj%DEALLOCATE()
END SUBROUTINE CheckFaces

END PROGRAM main
