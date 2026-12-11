!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Surface Neumann BCs of a vector field in a broken space
!
! The space of u is broken (order 2), see
! ApplySurfaceNeumannBC_test_2.toml. This is issue #721.
!
! Lines 1 to 4 are the complete boundary of a square. Line 1 has a
! constant flux, and lines 2 to 4 have the flux q(x, y).
! The first component has the flux of lines 2 to 4, and the second one
! the flux of line 1.
!
! The expected values are the integral of the cell basis times the flux.

PROGRAM main
USE AbstractFE_Class, ONLY: AbstractFE_
USE AbstractMesh_Class, ONLY: AbstractMesh_
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE ExceptionHandler_Class, ONLY: e
USE FEDOF_Class, ONLY: FEDOF_
USE FEDomain_Class, ONLY: FEDomain_
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE NeumannBC_Class, ONLY: NeumannBC_
USE Test_Method, ONLY: OK
USE VectorField_Class, ONLY: VectorField_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = &
                           "ApplySurfaceNeumannBC_test_2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP, constVal = 5.0_DFP

TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(VectorField_) :: u, nbcField
REAL(DFP) :: found(18), want1(18), want2(18)
INTEGER(I4B) :: tsize

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, dom=dom)
CALL nbcField%Initiate(NAME="nbcField", engine="NATIVE_SERIAL", &
                       spaceCompo=2_I4B, fedof=fedof, geofedof=geofedof)

CALL u%Set(VALUE=0.0_DFP)
CALL u%ApplySurfaceNeumannBC(nbcField=nbcField, scale=2.0_DFP, &
                             times=0.0_DFP)

want1 = 0.0_DFP
CALL AddReference(1_I4B, want1)
want2 = 0.0_DFP
CALL AddReference(2_I4B, want2)

! Test 1: values of both components
CALL u%Get(VALUE=found, tsize=tsize, spaceCompo=1_I4B)
CALL OK(ALL(ABS(found - 2.0_DFP * want1) .LT. tol), "component 1")
CALL u%Get(VALUE=found, tsize=tsize, spaceCompo=2_I4B)
CALL OK(ALL(ABS(found - 2.0_DFP * want2) .LT. tol), "component 2")

CALL nbcField%DEALLOCATE()
CALL u%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

!----------------------------------------------------------------------------
!                                                                AddReference
!----------------------------------------------------------------------------

! Add the integral of the cell basis times the exact flux to want
SUBROUTINE AddReference(ibc, want)
  INTEGER(I4B), INTENT(IN) :: ibc
  REAL(DFP), INTENT(INOUT) :: want(:)

  CLASS(AbstractMesh_), POINTER :: mesh
  CLASS(NeumannBC_), POINTER :: nbc
  CLASS(AbstractFE_), POINTER :: feptr, geofeptr
  TYPE(ElemShapeData_) :: elemsd, facetElemsd, geoElemsd, geoFacetElemsd
  TYPE(QuadraturePoint_) :: quad, facetQuad
  REAL(DFP) :: xij(3, 8), args(4), q
  INTEGER(I4B) :: con(100), tcon, ii, ips, iel, iface, nrow, ncol

  args = 0.0_DFP
  mesh => dom%GetMeshPointer()
  nbc => u%GetNBCPointer(ibc)

  DO ii = 1, nbc%GetTotalElemToFace()
    CALL nbc%GetElemToFace(indx=ii, localCellNumber=iel, &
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
      q = constVal
      IF (ibc .EQ. 1) THEN
        args(1:2) = facetElemsd%coord(1:2, ips)
        CALL Flux(args, 4_I4B, q)
      END IF
      q = q * facetElemsd%js(ips) * facetElemsd%ws(ips)
      want(con(1:tcon)) = want(con(1:tcon)) + q * elemsd%N(1:tcon, ips)
    END DO
  END DO

  NULLIFY (mesh, nbc, feptr, geofeptr)
END SUBROUTINE AddReference

!----------------------------------------------------------------------------
!                                                                        Flux
!----------------------------------------------------------------------------

! Order 2, so that the basis can represent it
SUBROUTINE Flux(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  REAL(DFP) :: x, y

  x = 0.1_DFP * args(1)
  y = 0.1_DFP * args(2)
  ans = 1.0_DFP + 2.0_DFP * x - 3.0_DFP * y
  ans = ans + x**2 + 2.0_DFP * y**2
END SUBROUTINE Flux

END PROGRAM main
