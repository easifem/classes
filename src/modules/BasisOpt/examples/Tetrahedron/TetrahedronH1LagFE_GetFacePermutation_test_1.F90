!> author: Vikas Sharma, Ph. D.
! date: 2026-12-17
! summary: TetrahedronH1LagFE_GetFacePermutation for all face orientations
!
! Each face of the reference tetrahedron gets the global node numbers
! 1, 2 and 3 in all six ways. FaceShapeMetaData_Triangle gives the face
! orientation, as the mesh does. The global DOFs of the face are the
! interior nodes of a triangle whose corners are sorted by global node
! number. For orders 4, 5 and 7, with equidistant and GLL points, the
! test checks:
!
! - Test 1: without face orientation the result is the identity.
! - Test 2: local interior node ans(k) of the face sits at global face
!   DOF k, for every face and every orientation.

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE ReferenceTriangle_Method, ONLY: FaceShapeMetaData_Triangle
USE Test_Method, ONLY: OK
USE TetrahedronInterpolationUtility, ONLY: FacetConnectivity_Tetrahedron
USE TetrahedronInterpolationUtility, ONLY: InterpolationPoint_Tetrahedron
USE TriangleInterpolationUtility, ONLY: InterpolationPoint_Triangle
IMPLICIT NONE

REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
INTEGER(I4B), PARAMETER :: orders(3) = [4, 5, 7]
INTEGER(I4B), PARAMETER :: gnum(3, 6) = RESHAPE( &
                           [1, 2, 3, 1, 3, 2, 2, 1, 3, 2, 3, 1, 3, 1, 2, &
                            3, 2, 1], [3, 6])
TYPE(BasisOpt_) :: obj
INTEGER(I4B) :: io, ip, ipt, p
CHARACTER(:), ALLOCATABLE :: name

CALL e%SetQuietMode(math%yes)

DO ip = 1, 2
  IF (ip .EQ. 1) THEN
    ipt = TypeInterpolationOpt%Equidistance
    name = "equidistance"
  ELSE
    ipt = TypeInterpolationOpt%GaussLegendreLobatto
    name = "GLL"
  END IF
  DO io = 1, SIZE(orders)
    p = orders(io)
    CALL Check(p, ipt, "order "//ToString(p)//", "//name//": ")
  END DO
END DO

CONTAINS

SUBROUTINE Check(order, ipType, msg)
  INTEGER(I4B), INTENT(IN) :: order
  !! order of the element
  INTEGER(I4B), INTENT(IN) :: ipType
  !! type of interpolation points
  CHARACTER(*), INTENT(IN) :: msg
  !! prefix of the test messages

  REAL(DFP), ALLOCATABLE :: tet(:, :), tri(:, :)
  INTEGER(I4B) :: faceCon(3, 4), faceOrient(3, 4), perm(30), face(3), &
                  sorted(3), orient(3), pos(3), nIn, a, b, iface, ig, k, &
                  tsize
  LOGICAL :: isok1, isok2

  CALL obj%Initiate(elemType=TypeElemNameOpt%Tetrahedron, nsd=3_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    order=order, ipType=ipType, &
                    quadratureIsHomogeneous=.TRUE., &
                    quadratureIsOrder=.TRUE., quadratureOrder=[2 * order])

  faceCon = FacetConnectivity_Tetrahedron(baseInterpol="LAGRANGE", &
                                          baseContinuity="H1")
  tet = InterpolationPoint_Tetrahedron(order=order, ipType=ipType, &
                                       layout="VEFC")
  nIn = (order - 1) * (order - 2) / 2

  ! Test 1: no face orientation
  isok1 = .TRUE.
  DO iface = 1, 4
    CALL obj%TetrahedronH1LagFE_GetFacePermutation( &
      localFaceNumber=iface, ans=perm, tsize=tsize)
    isok1 = isok1 .AND. (tsize .EQ. nIn)
    DO k = 1, nIn
      isok1 = isok1 .AND. (perm(k) .EQ. k)
    END DO
  END DO
  CALL OK(isok1, msg//"identity without face orientation")

  ! Test 2: every orientation of every face
  isok2 = .TRUE.
  DO ig = 1, 6
    face = gnum(:, ig)
    orient = 0
    CALL FaceShapeMetaData_Triangle(face=face, sorted_face=sorted, &
                                    faceOrient=orient)
    DO iface = 1, 4
      faceOrient(:, iface) = orient
    END DO
    CALL obj%SetFaceOrientation(faceOrient=faceOrient, tFace=4_I4B)

    ! positions in the listing, smallest global number first
    DO k = 1, 3
      pos(k) = FINDLOC(face, k, dim=1)
    END DO

    DO iface = 1, 4
      CALL obj%TetrahedronH1LagFE_GetFacePermutation( &
        localFaceNumber=iface, ans=perm, tsize=tsize)
      isok2 = isok2 .AND. (tsize .EQ. nIn)
      tri = InterpolationPoint_Triangle( &
            order=order, ipType=ipType, &
            xij=tet(1:3, faceCon(pos, iface)), layout="VEFC")
      a = 4 + 6 * (order - 1) + (iface - 1) * nIn
      b = SIZE(tri, 2) - nIn
      DO k = 1, nIn
        isok2 = isok2 .AND. &
                ALL(ABS(tet(1:3, a + perm(k)) - tri(1:3, b + k)) .LT. tol)
      END DO
    END DO
  END DO
  CALL OK(isok2, msg//"global face DOFs for all orientations")

  CALL obj%DEALLOCATE()
END SUBROUTINE Check

END PROGRAM main
