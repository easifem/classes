!> author: Vikas Sharma, Ph. D.
! date: 2026-12-11
! summary: Surface Neumann BCs of a space-time vector field in a broken
!   space
!
! The space of u is broken (order 2), and time is linear on [0, 1], see
! ApplySurfaceNeumannBC_test_2.toml. This is issue #721.
!
! Lines 1 to 4 are the complete boundary of a square. Line 1 has a
! constant flux, and lines 2 to 4 have the flux q(x, y) * (1 + 3 * t).
! The first component has the flux of lines 2 to 4, and the second one
! the flux of line 1.
!
! The expected values are the integral of the cell basis times the flux
! in space, times the integral in time. The time integrals are 1/2 and
! 1/2 for the constant flux, and 1 and 3/2 for the other flux.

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
USE STVectorField_Class, ONLY: STVectorField_
USE Test_Method, ONLY: OK
USE TimeFEDOF_Class, ONLY: TimeFEDOF_
IMPLICIT NONE

CHARACTER(*), PARAMETER :: tomlFileName = &
                           "ApplySurfaceNeumannBC_test_2.toml"
REAL(DFP), PARAMETER :: tol = 1.0E-8_DFP, constVal = 5.0_DFP, &
                        times(2) = [0.0_DFP, 1.0_DFP], &
                        timeFlux(2) = [1.0_DFP, 1.5_DFP], &
                        timeConst(2) = [0.5_DFP, 0.5_DFP]

TYPE(FEDomain_) :: dom
TYPE(FEDOF_), TARGET :: fedof, geofedof
TYPE(TimeFEDOF_), TARGET :: timefedof
TYPE(STVectorField_) :: u, nbcField
REAL(DFP) :: found(18), want1(18), want2(18)
INTEGER(I4B) :: tsize, itime

CALL e%SetQuietMode(math%yes)
CALL dom%ImportFromToml(filename=tomlFileName, tomlName="domain")
CALL u%ImportFromToml(tomlName="u", filename=tomlFileName, &
                      fedof=fedof, geofedof=geofedof, &
                      timefedof=timefedof, dom=dom)
CALL nbcField%Initiate(obj2=u, copyFull=math%no, &
                       copyStructure=math%yes, usePointer=math%yes)

CALL u%SetAll(VALUE=0.0_DFP)
CALL u%ApplySurfaceNeumannBC(nbcField=nbcField, scale=2.0_DFP, &
                             times=times)

want1 = 0.0_DFP
CALL AddReference(1_I4B, want1)
want2 = 0.0_DFP
CALL AddReference(2_I4B, want2)

! Test 1: values of both space and time components
DO itime = 1, 2
  CALL u%Get(VALUE=found, tsize=tsize, spaceCompo=1_I4B, timeCompo=itime)
  CALL OK(ALL(ABS(found - 2.0_DFP * timeFlux(itime) * want1) .LT. tol), &
          "component 1, time "//CHAR(48 + itime))
  CALL u%Get(VALUE=found, tsize=tsize, spaceCompo=2_I4B, timeCompo=itime)
  CALL OK(ALL(ABS(found - 2.0_DFP * timeConst(itime) * want2) .LT. tol), &
          "component 2, time "//CHAR(48 + itime))
END DO

CALL nbcField%DEALLOCATE()
CALL u%DEALLOCATE()
CALL timefedof%DEALLOCATE()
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

! Order 2 in space and order 1 in time, so that the basis can represent it
SUBROUTINE Flux(args, nargs, ans)
  REAL(DFP), INTENT(IN) :: args(:)
  INTEGER(I4B), INTENT(IN) :: nargs
  REAL(DFP), INTENT(INOUT) :: ans
  REAL(DFP) :: x, y

  x = 0.1_DFP * args(1)
  y = 0.1_DFP * args(2)
  ans = 1.0_DFP + 2.0_DFP * x - 3.0_DFP * y
  ans = ans + x**2 + 2.0_DFP * y**2
  ans = ans * (1.0_DFP + 3.0_DFP * args(4))
END SUBROUTINE Flux

END PROGRAM main
