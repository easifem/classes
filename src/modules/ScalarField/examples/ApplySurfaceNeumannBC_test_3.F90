!> author: Vikas Sharma, Ph. D.
! date: 2026-12-22
! summary: Surface Neumann BCs on 3D meshes, Lagrange orders 1 to 4
!
! The flux g = 1 + x + 2y + 3z acts on the whole boundary of the unit
! cube. ApplySurfaceNeumannBC gives the load F: F(i) is the integral of
! basis function i times g over the boundary. It uses the face functions
! and the facet DOFs of each boundary face.
!
! The test computes the same integral with the cell functions and the
! cell DOFs: on each boundary face, at each quadrature point of the
! face, it adds g times the cell functions there. The cell functions are
! oriented by the cell, so this reference does not depend on the order
! of the face functions.
!
! From order 3, edges and faces have more than one interior function. If
! the face functions did not follow the facet DOFs, F would put the
! values on the wrong DOFs, and F would differ from the reference. The
! test also checks that the sum of F is the integral of g over the
! boundary, 24.
!
! The meshes are a box of two Hexahedron8 cells and a cube of
! Tetrahedron4 cells, both with faces of all orientations. The space is
! continuous.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: InterfaceScalarSubroutine
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: quadopt => TypeQuadratureOpt
USE Display_Method, ONLY: ToString
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE HDF5File_Class, ONLY: HDF5File_
USE MeshSelection_Class, ONLY: MeshSelection_
USE MSHFile_Class, ONLY: MSHFile_
USE NeumannBC_Class, ONLY: NeumannBC_
USE NeumannBC_Class, ONLY: NeumannBCPointer_
USE ScalarField_Class, ONLY: ScalarField_
USE Test_Method, ONLY: OK
USE UserFunction_Class, ONLY: UserFunction_
IMPLICIT NONE

CHARACTER(12), PARAMETER :: fixtures(2) = ["h1_hex8_box ", "h1_tet4_cube"]
CHARACTER(*), PARAMETER :: h5name = "ApplySurfaceNeumannBC_test_3.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP

TYPE(FEDomain_), TARGET :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
INTEGER(I4B) :: ifix, order

CALL e%SetQuietMode(math%yes)

DO ifix = 1, SIZE(fixtures)
  CALL ReadMesh(TRIM(fixtures(ifix)))
  CALL geofedof%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                         baseInterpolation="Lagrange", &
                         ipType=ipopt%Equidistance)
  DO order = 1, 4
    CALL TestNBC(TRIM(fixtures(ifix))//" Lagrange "//ToString(order)//": ")
  END DO
  CALL geofedof%DEALLOCATE()
  CALL dom%DEALLOCATE()
END DO

CONTAINS

!----------------------------------------------------------------------------
!                                                                    ReadMesh
!----------------------------------------------------------------------------

SUBROUTINE ReadMesh(fixture)
  CHARACTER(*), INTENT(IN) :: fixture
  TYPE(HDF5File_) :: meshfile
  TYPE(MSHFile_) :: mshfile

  CALL mshfile%Initiate(filename="./fixtures/"//fixture//".msh.txt", &
                        STATUS="OLD", ACTION="READ")
  CALL mshfile%OPEN()
  CALL mshfile%READ()
  CALL meshfile%Initiate(filename=h5name, mode="NEW")
  CALL meshfile%SetOverwriteStat(.TRUE.)
  CALL meshfile%OPEN()
  CALL mshfile%Export(hdf5=meshfile, group="")
  CALL mshfile%DEALLOCATE()
  CALL dom%Initiate(meshfile, "")
  CALL meshfile%DEALLOCATE()
END SUBROUTINE ReadMesh

!----------------------------------------------------------------------------
!                                                                     TestNBC
!----------------------------------------------------------------------------

SUBROUTINE TestNBC(label)
  CHARACTER(*), INTENT(IN) :: label
  TYPE(ScalarField_) :: u, nbcField
  TYPE(NeumannBC_), TARGET :: nbc(1)
  TYPE(NeumannBCPointer_) :: nbcptr(1)
  TYPE(MeshSelection_) :: boundary
  TYPE(UserFunction_), POINTER :: fluxFunc
  !! nbc frees it
  PROCEDURE(InterfaceScalarSubroutine), POINTER :: funcptr
  REAL(DFP), ALLOCATABLE :: found(:), want(:)
  INTEGER(I4B) :: tsize

  CALL fedof%Initiate( &
    order=order, dom=dom, baseContinuity="H1", &
    baseInterpolation="Lagrange", ipType=ipopt%Equidistance, &
    quadratureIsHomogeneous=math%yes, &
    quadratureType=[quadopt%GaussLegendre], &
    quadratureIsOrder=math%yes, quadratureOrder=[8_I4B])
  CALL u%Initiate(NAME="u", engine="NATIVE_SERIAL", &
                  fedof=fedof, geofedof=geofedof)
  CALL nbcField%Initiate(NAME="nbcField", engine="NATIVE_SERIAL", &
                         fedof=fedof, geofedof=geofedof)

  ! Neumann condition with the flux g on the six faces of the cube
  CALL boundary%Initiate(isSelectionByMeshID=math%yes)
  CALL boundary%Add(dim=2, meshID=[1, 2, 3, 4, 5, 6])
  CALL boundary%Set()
  CALL nbc(1)%Initiate(boundary=boundary, dom=dom, idof=1_I4B, &
                       isUserFunction=math%yes, &
                       nodalValueType=fevaropt%space)
  CALL boundary%DEALLOCATE()
  ALLOCATE (fluxFunc)
  CALL fluxFunc%Initiate(name="g", returnType=fevaropt%scalar, &
                         argType=fevaropt%space, numArgs=4_I4B, &
                         numReturns=1_I4B)
  funcptr => Flux
  CALL fluxFunc%SetScalarFunctionPointer(funcptr)
  CALL nbc(1)%Set(userFunction=fluxFunc)
  nbcptr(1)%ptr => nbc(1)

  ALLOCATE (found(fedof%GetTotalDOF()), want(fedof%GetTotalDOF()))

  CALL u%Set(VALUE=0.0_DFP)
  CALL u%ApplySurfaceNeumannBC(nbc=nbcptr, nbcField=nbcField, &
                               scale=1.0_DFP)
  CALL u%Get(VALUE=found, tsize=tsize)

  want = 0.0_DFP
  CALL AddReference(nbc(1), want)

  CALL OK(ABS(SUM(found) - 24.0_DFP) .LT. tol, label//"sum of F is 24")
  CALL OK(MAXVAL(ABS(found - want)) .LT. tol, &
          label//"F equals the reference of the cell functions")

  nbcptr(1)%ptr => NULL()
  CALL nbc(1)%DEALLOCATE()
  CALL nbcField%DEALLOCATE()
  CALL u%DEALLOCATE()
  CALL fedof%DEALLOCATE()
END SUBROUTINE TestNBC

!----------------------------------------------------------------------------
!                                                                AddReference
!----------------------------------------------------------------------------

! Add the integral of the cell functions times g over the faces of bc
SUBROUTINE AddReference(bc, want)
  TYPE(NeumannBC_), INTENT(INOUT) :: bc
  REAL(DFP), INTENT(INOUT) :: want(:)

  CLASS(AbstractMesh_), POINTER :: mesh
  CLASS(AbstractFE_), POINTER :: feptr, geofeptr
  TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd
  TYPE(QuadraturePoint_) :: quad, facetQuad
  REAL(DFP) :: xij(3, 8), args(4), q
  INTEGER(I4B) :: con(200), tcon, ii, ips, iel, iface, nrow, ncol

  args = 0.0_DFP
  mesh => dom%GetMeshPointer()

  DO ii = 1, bc%GetTotalElemToFace()
    CALL bc%GetElemToFace(indx=ii, localCellNumber=iel, &
                          localFaceNumber=iface)
    CALL fedof%SetFE(globalElement=iel, islocal=math%yes)
    feptr => fedof%GetFEPointer(globalElement=iel, islocal=math%yes)
    CALL geofedof%SetFE(globalElement=iel, islocal=math%yes)
    geofeptr => geofedof%GetFEPointer(globalElement=iel, islocal=math%yes)
    CALL mesh%GetNodeCoord(nodeCoord=xij, nrow=nrow, ncol=ncol, &
                           globalElement=iel, islocal=math%yes)
    CALL feptr%GetGlobalFacetElemShapeData2( &
      geofeptr=geofeptr, elemsd=elemsd, facetElemsd=facetElemsd, &
      geoElemsd=geoElemsd, geoFacetElemsd=geoFacetElemsd, &
      localFaceNumber=iface, quad=quad, facetQuad=facetQuad, xij=xij)
    CALL fedof%GetConnectivity_(globalElement=iel, islocal=math%yes, &
                                opt="A", ans=con, tsize=tcon)
    DO ips = 1, facetElemsd%nips
      args(1:3) = facetElemsd%coord(1:3, ips)
      CALL Flux(args, 4_I4B, q)
      q = q * facetElemsd%js(ips) * facetElemsd%ws(ips)
      want(con(1:tcon)) = want(con(1:tcon)) + q * elemsd%N(1:tcon, ips)
    END DO
  END DO

  NULLIFY (mesh, feptr, geofeptr)
END SUBROUTINE AddReference

!----------------------------------------------------------------------------
!                                                                        Flux
!----------------------------------------------------------------------------

SUBROUTINE Flux(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans

  ans = 1.0_DFP + args(1) + 2.0_DFP * args(2) + 3.0_DFP * args(3)
END SUBROUTINE Flux

END PROGRAM main
