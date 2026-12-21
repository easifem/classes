!> author: Vikas Sharma, Ph. D.
! date: 2026-12-21
! summary: HDF5 round trip of space, space-time and normal conditions
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
! The boundary is line 1 of square_3x2.h5 (the bottom edge). The space is
! H1 Lagrange of order 1, so the boundary has three DOFs.
!
! Each condition is exported to its own group of Export_test_2.h5. Import
! reads it into a second object. The tests check that:
!
! - Get of the imported object gives the three values of a space
!   condition,
! - Get gives the 3 x 2 values of a space-time condition,
! - isNormal and isTangent are kept, one at a time,
! - a file without isNormal and isTangent (an old file) can be read, and
!   both are then false.
!
! The test deletes the file at the end.

PROGRAM main
USE BaseType, ONLY: fevaropt => TypeFEVariableOpt
USE BaseType, ONLY: ipopt => TypeInterpolationOpt
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: quadopt => TypeQuadratureOpt
USE DirichletBC_Class, ONLY: DirichletBC_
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

CHARACTER(*), PARAMETER :: meshFileName = "./meshdata/square_3x2.h5"
CHARACTER(*), PARAMETER :: filename = "./Export_test_2.h5"
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
REAL(DFP), PARAMETER :: spaceVal(3) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
REAL(DFP), PARAMETER :: stVal(3, 2) = RESHAPE( &
                        [1.0_DFP, 2.0_DFP, 3.0_DFP, &
                         4.0_DFP, 5.0_DFP, 6.0_DFP], [3, 2])
TYPE(FEDomain_), TARGET :: dom
TYPE(HDF5File_) :: meshfile, h5
TYPE(MeshSelection_) :: boundary
TYPE(FEDOF_) :: fedof, geofedof
TYPE(DirichletBC_) :: obj, obj2
INTEGER(I4B) :: nodeNum(20), nrow, ncol, unitno
REAL(DFP) :: nodalValue(20, 5)
LOGICAL(LGT) :: isNormal, isTangent, isok

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=meshFileName, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
CALL meshfile%DEALLOCATE()

CALL boundary%Initiate(isSelectionByMeshID=math%yes)
CALL boundary%Add(dim=1, meshID=[1])
CALL boundary%Set()

CALL geofedof%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                       baseInterpolation="Lagrange", &
                       ipType=ipopt%Equidistance)
CALL fedof%Initiate( &
  order=1_I4B, dom=dom, baseContinuity="H1", baseInterpolation="Lagrange", &
  ipType=ipopt%Equidistance, quadratureIsHomogeneous=math%yes, &
  quadratureType=[quadopt%GaussLegendre], quadratureIsOrder=math%yes, &
  quadratureOrder=[2_I4B])

CALL h5%Initiate(filename=filename, mode="NEW")
CALL h5%OPEN()

CALL obj%Initiate(boundary=boundary, dom=dom, nodalValueType=fevaropt%space)
CALL obj%Set(spaceNodalValue=spaceVal)
CALL obj%Export(hdf5=h5, group="/space")

CALL obj%Initiate(boundary=boundary, dom=dom, &
                  nodalValueType=fevaropt%spacetime)
CALL obj%Set(spaceTimeNodalValue=stVal)
CALL obj%Export(hdf5=h5, group="/spacetime")

CALL obj%Initiate(boundary=boundary, dom=dom, isNormal=math%yes)
CALL obj%Set(constantNodalValue=1.0_DFP)
CALL obj%Export(hdf5=h5, group="/normal")

CALL obj%Initiate(boundary=boundary, dom=dom, isTangent=math%yes)
CALL obj%Set(constantNodalValue=1.0_DFP)
CALL obj%Export(hdf5=h5, group="/tangent")

! A group with the data of an old file
CALL h5%WRITE(dsetname="/old/name", vals="old")
CALL h5%WRITE(dsetname="/old/idof", vals=2_I4B)
CALL h5%WRITE(dsetname="/old/nodalValueType", vals="CONSTANT")
CALL h5%WRITE(dsetname="/old/isUserFunction", vals=math%no)
CALL h5%WRITE(dsetname="/old/isUseExternal", vals=math%no)
CALL h5%WRITE(dsetname="/old/nodalValue", vals=7.0_DFP)
CALL boundary%Export(hdf5=h5, group="/old/boundary")
CALL h5%DEALLOCATE()

CALL h5%Initiate(filename=filename, mode="READ")
CALL h5%OPEN()

! Test 1: space values
CALL obj2%IMPORT(hdf5=h5, group="/space", dom=dom)
CALL obj2%Get(fedof=fedof, geofedof=geofedof, nodeNum=nodeNum, &
              nodalValue=nodalValue, nrow=nrow, ncol=ncol)
isok = nrow .EQ. 3 .AND. ncol .EQ. 1
CALL OK(isok, "space: nrow = 3, ncol = 1")
IF (isok) isok = ALL(ABS(nodalValue(1:3, 1) - spaceVal) .LT. tol)
CALL OK(isok, "space: values")

! Test 2: space-time values
CALL obj2%IMPORT(hdf5=h5, group="/spacetime", dom=dom)
CALL obj2%Get(fedof=fedof, geofedof=geofedof, nodeNum=nodeNum, &
              nodalValue=nodalValue, nrow=nrow, ncol=ncol)
isok = nrow .EQ. 3 .AND. ncol .EQ. 2
CALL OK(isok, "space-time: nrow = 3, ncol = 2")
IF (isok) isok = ALL(ABS(nodalValue(1:3, 1:2) - stVal) .LT. tol)
CALL OK(isok, "space-time: values")

! Test 3: isNormal and isTangent
CALL obj2%GetParam(isNormal=isNormal, isTangent=isTangent)
CALL OK(.NOT. (isNormal .OR. isTangent), "space-time: ordinary condition")

CALL obj2%IMPORT(hdf5=h5, group="/normal", dom=dom)
CALL obj2%GetParam(isNormal=isNormal, isTangent=isTangent)
CALL OK(isNormal .AND. .NOT. isTangent, "normal: isNormal is kept")
CALL OK(obj2%GetDOFNo() .EQ. 0, "normal: idof is 0")

CALL obj2%IMPORT(hdf5=h5, group="/tangent", dom=dom)
CALL obj2%GetParam(isNormal=isNormal, isTangent=isTangent)
CALL OK(isTangent .AND. .NOT. isNormal, "tangent: isTangent is kept")

! Test 4: a file without isNormal and isTangent
CALL obj2%IMPORT(hdf5=h5, group="/old", dom=dom)
CALL obj2%GetParam(isNormal=isNormal, isTangent=isTangent)
CALL OK(.NOT. (isNormal .OR. isTangent), "old file: ordinary condition")
isok = obj2%GetDOFNo() .EQ. 2 .AND. &
       ABS(obj2%GetConstantNodalValue() - 7.0_DFP) .LT. tol
CALL OK(isok, "old file: idof and value")

CALL h5%DEALLOCATE()
CALL obj%DEALLOCATE()
CALL obj2%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL boundary%DEALLOCATE()
CALL dom%DEALLOCATE()
OPEN (NEWUNIT=unitno, FILE=filename, STATUS="OLD", ACTION="READ")
CLOSE (unitno, STATUS="DELETE")
END PROGRAM main
