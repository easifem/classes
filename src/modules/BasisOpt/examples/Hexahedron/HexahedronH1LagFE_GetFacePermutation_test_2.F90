!> author: Vikas Sharma, Ph. D.
! date: 2026-12-19
! summary: HexahedronH1LagFE_GetFacePermutation for all face orientations
!
! Each face of the reference hexahedron gets the global node numbers 1 to
! 4 in all 24 ways. They cover the 8 orientations of a quadrangle.
! FaceShapeMetaData_Quadrangle gives the face orientation, as the mesh
! does. The global DOFs of the face are the interior nodes of a
! quadrangle. Its first corner has the smallest global number, and the
! second is the neighbour with the smaller number. The test checks:
!
! - Test 1: without face orientation the result is the identity.
! - Test 2: interior node ans(k) of the cell's face block sits at global
!   face DOF k, for every face and every numbering.
! - Test 3: the 24 numberings give 8 different orientations.
!
! It runs with the orders 3, 4 and 5, with equidistant and GLL points,
! and with the orders (2, 3, 4) and (1, 3, 5).

PROGRAM main
USE BaseType, ONLY: TypeElemNameOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HexahedronInterpolationUtility, ONLY: FacetConnectivity_Hexahedron
USE HexahedronInterpolationUtility, ONLY: InterpolationPoint_Hexahedron_
USE QuadrangleInterpolationUtility, ONLY: InterpolationPoint_Quadrangle_
USE ReferenceQuadrangle_Method, ONLY: FaceShapeMetaData_Quadrangle
USE Test_Method, ONLY: OK
IMPLICIT NONE

INTEGER(I4B) :: p

CALL e%SetQuietMode(math%yes)

DO p = 3, 5
  CALL CheckFaces([p, p, p], ipopt%Equidistance, "equidistance")
  CALL CheckFaces([p, p, p], ipopt%GaussLegendreLobatto, "GLL")
END DO
CALL CheckFaces([2, 3, 4], ipopt%Equidistance, "equidistance")
CALL CheckFaces([1, 3, 5], ipopt%Equidistance, "equidistance")

CONTAINS

SUBROUTINE CheckFaces(ord, ipType, ipName)
  INTEGER(I4B), INTENT(IN) :: ord(3), ipType
  CHARACTER(*), INTENT(IN) :: ipName
  REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
  INTEGER(I4B), PARAMETER :: faceAxis(2, 6) = RESHAPE( &
                             [2, 1, 1, 2, 3, 2, 2, 3, 1, 3, 1, 3], [2, 6])
  TYPE(BasisOpt_) :: obj
  REAL(DFP) :: ref(3, 8), points(3, 216), quad(3, 36)
  INTEGER(I4B) :: faceCon(4, 6), perm(16), face(4), sorted(4), orient(3), &
                  faceOrient(3, 6), pos(4), g1, g2, g3, ii, k, iface, a, &
                  b, nin, offset, tsize, nrow, ncol, code
  LOGICAL :: isok1, isok2, isFound(0:7)
  CHARACTER(:), ALLOCATABLE :: msg

  msg = "orders "//ToString(ord(1))//ToString(ord(2))//ToString(ord(3))// &
        ", "//ipName//": "

  CALL obj%Initiate(elemType=TypeElemNameOpt%Hexahedron, nsd=3_I4B, &
                    baseContinuity="H1", baseInterpolation="Lagrange", &
                    anisoOrder=ord, ipType=ipType, &
                    quadratureIsHomogeneous=math%yes, &
                    quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])
  CALL obj%GetRefElemCoord(ans=ref, nrow=nrow, ncol=ncol)
  CALL InterpolationPoint_Hexahedron_( &
    p=ord(1), q=ord(2), r=ord(3), ipType1=ipType, ipType2=ipType, &
    ipType3=ipType, ans=points, nrow=nrow, ncol=ncol, layout="VEFC", &
    xij=ref)
  faceCon = FacetConnectivity_Hexahedron(baseInterpol="LAGRANGE", &
                                         baseContinuity="H1")

  ! Test 1: no face orientation
  isok1 = .TRUE.
  DO iface = 1, 6
    CALL obj%HexahedronH1LagFE_GetFacePermutation( &
      localFaceNumber=iface, ans=perm, tsize=tsize)
    nin = PRODUCT(ord(faceAxis(:, iface)) - 1)
    isok1 = isok1 .AND. (tsize .EQ. nin)
    isok1 = isok1 .AND. ALL(perm(1:nin) .EQ. [(ii, ii=1, nin)])
  END DO
  CALL OK(isok1, msg//"identity without face orientation")

  ! Test 2: every global numbering of the corners
  isok2 = .TRUE.
  isFound = .FALSE.
  DO g1 = 1, 4
    DO g2 = 1, 4
      g3Loop: DO g3 = 1, 4
        IF (g1 .EQ. g2 .OR. g1 .EQ. g3 .OR. g2 .EQ. g3) CYCLE g3Loop
        face = [g1, g2, g3, 10 - g1 - g2 - g3]
        CALL FaceShapeMetaData_Quadrangle(face=face, sorted_face=sorted, &
                                          faceOrient=orient)
        code = SUM(MERGE([1, 2, 4], 0, orient .EQ. 1))
        isFound(code) = .TRUE.
        DO iface = 1, 6
          faceOrient(:, iface) = orient
        END DO
        CALL obj%SetFaceOrientation(faceOrient=faceOrient, tFace=6_I4B)

        ! Positions of the global corners in the listing
        pos(1) = FINDLOC(face, 1, dim=1)
        pos(2) = MODULO(pos(1), 4) + 1
        pos(4) = MODULO(pos(1) + 2, 4) + 1
        pos(3) = MODULO(pos(1) + 1, 4) + 1
        IF (face(pos(2)) .GT. face(pos(4))) pos([2, 4]) = pos([4, 2])

        offset = 8 + 4 * (SUM(ord) - 3)
        DO iface = 1, 6
          CALL obj%HexahedronH1LagFE_GetFacePermutation( &
            localFaceNumber=iface, ans=perm, tsize=tsize)
          nin = PRODUCT(ord(faceAxis(:, iface)) - 1)
          isok2 = isok2 .AND. (tsize .EQ. nin)

          ! Positions 1-2 and 3-4 lie along face direction 1
          a = ord(faceAxis(1, iface))
          b = ord(faceAxis(2, iface))
          IF ((pos(1) + pos(2) .NE. 3) .AND. (pos(1) + pos(2) .NE. 7)) THEN
            a = ord(faceAxis(2, iface))
            b = ord(faceAxis(1, iface))
          END IF
          CALL InterpolationPoint_Quadrangle_( &
            p=a, q=b, ipType1=ipType, ipType2=ipType, ans=quad, nrow=nrow, &
            ncol=ncol, layout="VEFC", xij=ref(:, faceCon(pos, iface)))
          DO k = 1, nin
            isok2 = isok2 .AND. ALL(ABS(points(:, offset + perm(k)) &
                                        - quad(:, ncol - nin + k)) .LT. tol)
          END DO
          offset = offset + nin
        END DO
      END DO g3Loop
    END DO
  END DO
  CALL OK(isok2, msg//"global face DOFs for all numberings")
  CALL OK(ALL(isFound), msg//"the numberings give 8 orientations")

  CALL obj%DEALLOCATE()
END SUBROUTINE CheckFaces

END PROGRAM main
