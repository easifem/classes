!> author: Vikas Sharma, Ph. D.
! date: 2026-12-24
! summary: Boundary faces and edges selected by element number and by box
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
!
! 2D: square_3x2.h5 is the square [0, 10] x [0, 10] with two Quadrangle4
! cells. The bottom edge is line 1 with two line elements. The test selects
! it by mesh ID, element number, box, and all of them together. Each time
! the boundary must have the two faces (cell 1, face 1), (cell 2, face 1),
! and 2 * order + 1 DOFs.
!
! 3D: small_hexa8_mesh.h5 is a box with Hexahedron8 cells. The test selects
! the side x = xmin and one edge of it by box, and compares them with the
! same selection by element number.

PROGRAM main
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: BoundingBox_
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: quadopt => TypeQuadratureOpt
USE BoundingBox_Method, ONLY: BoundingBox
USE DirichletBC_Class, ONLY: DirichletBC_
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE GlobalData, ONLY: LGT
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE Test_Method, ONLY: OK
IMPLICIT NONE

REAL(DFP), PARAMETER :: zero = 0.0_DFP
TYPE(FEDomain_), TARGET :: dom
CLASS(AbstractMesh_), POINTER :: bmesh
TYPE(MeshSelection_) :: boundary
TYPE(BoundingBox_) :: box
INTEGER(I4B) :: elems(500), telems
REAL(DFP) :: x0(3), x1(3)

CALL e%SetQuietMode(math%yes)

! 2D mesh
CALL OpenDomain("./meshdata/square_3x2.h5")
bmesh => dom%GetMeshPointer(dim=1_I4B)
CALL bmesh%GetElemNum_(meshid=1_I4B, ans=elems, tsize=telems, &
                       islocal=math%no)
box = BoundingBox(nsd=2_I4B, &
                  lim=[zero, 10.0_DFP, zero, zero, zero, zero])

! Test 1: mesh ID
CALL boundary%Initiate()
CALL boundary%Add(dim=1, meshID=[1])
CALL Check2D("mesh ID")

! Test 2: element number
CALL boundary%Initiate()
CALL boundary%Add(dim=1, elemNum=elems(1:telems))
CALL Check2D("elemNum")

! Test 3: box
CALL boundary%Initiate()
CALL boundary%Add(dim=1, box=[box])
CALL Check2D("box")

! Test 4: an element in several selections is used once
CALL boundary%Initiate()
CALL boundary%Add(dim=1, meshID=[1], elemNum=elems(1:telems), box=[box])
CALL boundary%Set()
BLOCK
  TYPE(DirichletBC_) :: obj
  CALL obj%Initiate(boundary=boundary, dom=dom)
  CALL obj%SetElemToLocalBoundary()
  CALL OK(HasBottomFaces(obj), "all together: each face once")
  CALL obj%DEALLOCATE()
END BLOCK

! Test 5: a selection by node number has no faces
CALL boundary%Initiate()
CALL boundary%Add(nodeNum=[1, 5, 2])
CALL boundary%Set()
BLOCK
  TYPE(DirichletBC_) :: obj
  CALL obj%Initiate(boundary=boundary, dom=dom)
  CALL obj%SetElemToLocalBoundary()
  CALL OK(obj%GetTotalElemToFace() .EQ. 0, "nodeNum: no faces")
  CALL obj%DEALLOCATE()
END BLOCK
CALL dom%DEALLOCATE()

! 3D mesh
CALL OpenDomain("./meshdata/small_hexa8_mesh.h5")
CALL GetLimits()

! Test 6: the side x = xmin
box = BoundingBox(nsd=3_I4B, lim=[x0(1), x0(1), x0(2), x1(2), x0(3), x1(3)])
CALL Check3D(2_I4B, "side")

! Test 7: the edge x = xmin, y = ymin
box = BoundingBox(nsd=3_I4B, lim=[x0(1), x0(1), x0(2), x0(2), x0(3), x1(3)])
CALL Check3D(1_I4B, "edge")

CALL boundary%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

SUBROUTINE OpenDomain(filename)
  CHARACTER(*), INTENT(IN) :: filename
  TYPE(HDF5File_) :: meshfile

  CALL meshfile%Initiate(filename=filename, mode="READ")
  CALL meshfile%OPEN()
  CALL dom%Initiate(meshfile, "")
  CALL meshfile%DEALLOCATE()
END SUBROUTINE OpenDomain

! True if the faces are (cell 1, face 1), (cell 2, face 1) in any order
FUNCTION HasBottomFaces(obj) RESULT(ans)
  TYPE(DirichletBC_), INTENT(INOUT) :: obj
  LOGICAL(LGT) :: ans
  INTEGER(I4B) :: cells(2), faces(2), ii

  ans = obj%GetTotalElemToFace() .EQ. 2
  IF (.NOT. ans) RETURN

  DO ii = 1, 2
    CALL obj%GetElemToFace(indx=ii, localCellNumber=cells(ii), &
                           localFaceNumber=faces(ii))
  END DO
  ans = ALL(faces .EQ. 1) .AND. ANY(cells .EQ. 1) .AND. ANY(cells .EQ. 2)
END FUNCTION HasBottomFaces

! Faces and number of DOFs of the bottom edge
SUBROUTINE Check2D(msg)
  CHARACTER(*), INTENT(IN) :: msg
  TYPE(DirichletBC_) :: obj
  TYPE(FEDOF_) :: fedof
  INTEGER(I4B) :: order, nodeNum(20), tsize, i1, i2, i3

  CALL boundary%Set()
  DO order = 1, 3
    CALL fedof%Initiate( &
      order=order, dom=dom, baseContinuity="H1", &
      baseInterpolation="Lagrange", isBrokenSpace=math%no, &
      ipType=ipopt%Equidistance, quadratureIsHomogeneous=math%yes, &
      quadratureType=[quadopt%GaussLegendre], &
      quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])
    CALL obj%Initiate(boundary=boundary, dom=dom)

    CALL OK(obj%GetTotalNodeNum(fedof) .EQ. 2 * order + 1, &
            msg//": GetTotalNodeNum, order="//ToString(order))
    CALL obj%GetNodeNumber(fedof=fedof, nodeNum=nodeNum, tsize=tsize, &
                           iNodeOnNode=i1, iNodeOnFace=i2, iNodeOnEdge=i3)
    CALL OK(tsize .EQ. 2 * order + 1, &
            msg//": GetNodeNumber, order="//ToString(order))
    CALL OK(HasBottomFaces(obj), msg//": faces, order="//ToString(order))

    CALL obj%DEALLOCATE()
    CALL fedof%DEALLOCATE()
  END DO
END SUBROUTINE Check2D

! Limits x0 and x1 of the 3D mesh
SUBROUTINE GetLimits()
  REAL(DFP), ALLOCATABLE :: xij(:, :)

  CALL dom%GetNodeCoord(nodeCoord=xij)
  x0 = MINVAL(xij(1:3, :), dim=2)
  x1 = MAXVAL(xij(1:3, :), dim=2)
END SUBROUTINE GetLimits

! Compare the selection by box with the elements of dimension dim which
! have their nodes in the box
SUBROUTINE Check3D(dim, msg)
  INTEGER(I4B), INTENT(IN) :: dim
  CHARACTER(*), INTENT(IN) :: msg
  REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
  TYPE(DirichletBC_) :: byBox, byElem
  REAL(DFP) :: xij(3, 8)
  INTEGER(I4B) :: iel, nrow, ncol, ii, a(2), b(2)
  LOGICAL(LGT) :: isok

  bmesh => dom%GetMeshPointer(dim=dim)
  telems = 0
  elemloop: DO iel = 1, bmesh%GetTotalElements()
    CALL bmesh%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                            globalElement=iel, islocal=math%yes)
    isok = ALL(ABS(xij(1, 1:ncol) - x0(1)) .LT. tol)
    IF (dim .EQ. 1) isok = isok .AND. &
                           ALL(ABS(xij(2, 1:ncol) - x0(2)) .LT. tol)
    IF (.NOT. isok) CYCLE elemloop
    telems = telems + 1
    elems(telems) = bmesh%GetGlobalElemNumber(iel)
  END DO elemloop
  CALL OK(telems .GT. 0, msg//": the mesh has elements in the box")

  CALL boundary%Initiate()
  CALL boundary%Add(dim=dim, box=[box])
  CALL boundary%Set()
  CALL byBox%Initiate(boundary=boundary, dom=dom)
  CALL byBox%SetElemToLocalBoundary()

  CALL boundary%Initiate()
  CALL boundary%Add(dim=dim, elemNum=elems(1:telems))
  CALL boundary%Set()
  CALL byElem%Initiate(boundary=boundary, dom=dom)
  CALL byElem%SetElemToLocalBoundary()

  IF (dim .EQ. 2) THEN
    CALL OK(byBox%GetTotalElemToFace() .EQ. telems, msg//": total faces")
    CALL OK(byElem%GetTotalElemToFace() .EQ. telems, &
            msg//": total faces, elemNum")
    isok = math%yes
    DO ii = 1, telems
      CALL byBox%GetElemToFace(indx=ii, localCellNumber=a(1), &
                               localFaceNumber=a(2))
      CALL byElem%GetElemToFace(indx=ii, localCellNumber=b(1), &
                                localFaceNumber=b(2))
      isok = isok .AND. ALL(a .EQ. b) .AND. ALL(a .GT. 0)
    END DO
    CALL OK(isok, msg//": same faces")
  ELSE
    CALL OK(byBox%GetTotalElemToFace() .EQ. 0, msg//": no faces")
    CALL OK(byBox%GetTotalElemToEdge() .EQ. telems, msg//": total edges")
    CALL OK(byElem%GetTotalElemToEdge() .EQ. telems, &
            msg//": total edges, elemNum")
    isok = math%yes
    DO ii = 1, telems
      CALL byBox%GetElemToEdge(indx=ii, localCellNumber=a(1), &
                               localEdgeNumber=a(2))
      CALL byElem%GetElemToEdge(indx=ii, localCellNumber=b(1), &
                                localEdgeNumber=b(2))
      isok = isok .AND. ALL(a .EQ. b) .AND. ALL(a .GT. 0)
    END DO
    CALL OK(isok, msg//": same edges")
  END IF

  CALL byBox%DEALLOCATE()
  CALL byElem%DEALLOCATE()
END SUBROUTINE Check3D

END PROGRAM main
