!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set a constant value and the nodal value type of a BC
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
!
! square_3x2.h5 is the square [0, 10] x [0, 10] with two Quadrangle4
! cells. The boundary is line 1, the bottom edge, with nodes 1, 5, 2.
! The space is H1 Lagrange of order 1.
!
! The tests check that:
!
! - SetConstantNodalValue makes the condition constant, even when it was
!   initiated with another nodal value type, and sets its value,
! - Get then gives this value at the three boundary DOFs,
! - SetNodalValueType changes only the nodal value type.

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
REAL(DFP), PARAMETER :: tol = 1.0E-12_DFP
TYPE(FEDomain_), TARGET :: dom
TYPE(HDF5File_) :: meshfile
TYPE(MeshSelection_) :: boundary
TYPE(FEDOF_) :: fedof, geofedof
TYPE(DirichletBC_) :: obj

CALL e%SetQuietMode(math%yes)

CALL meshfile%Initiate(filename=meshFileName, mode="READ")
CALL meshfile%OPEN()
CALL dom%Initiate(meshfile, "")
CALL meshfile%DEALLOCATE()

CALL geofedof%Initiate(order=1_I4B, dom=dom, baseContinuity="H1", &
                       baseInterpolation="Lagrange", &
                       ipType=ipopt%Equidistance)

CALL fedof%Initiate( &
  order=1_I4B, dom=dom, baseContinuity="H1", baseInterpolation="Lagrange", &
  isBrokenSpace=math%no, ipType=ipopt%Equidistance, &
  quadratureIsHomogeneous=math%yes, &
  quadratureType=[quadopt%GaussLegendre], &
  quadratureIsOrder=math%yes, quadratureOrder=[4_I4B])

CALL boundary%Initiate(isSelectionByMeshID=math%yes)
CALL boundary%Add(dim=1, meshID=[1])
CALL boundary%Set()

! Initiate with a space value type; SetConstantNodalValue makes it constant
CALL obj%Initiate(boundary=boundary, dom=dom, &
                  nodalValueType=fevaropt%space)

! Test 1: SetConstantNodalValue sets the type and the value
BLOCK
  INTEGER(I4B) :: nodalValueType
  LOGICAL(LGT) :: isUseExternal

  CALL obj%SetConstantNodalValue(4.0_DFP)
  CALL obj%GetParam(nodalValueType=nodalValueType, &
                    isUseExternal=isUseExternal)

  CALL OK(nodalValueType .EQ. fevaropt%constant, &
          "SetConstantNodalValue: nodalValueType is constant")
  CALL OK(ABS(obj%GetConstantNodalValue() - 4.0_DFP) .LT. tol, &
          "SetConstantNodalValue: GetConstantNodalValue")
  CALL OK(.NOT. (obj%IsUseFunction() .OR. isUseExternal), &
          "SetConstantNodalValue: no function, not external")
END BLOCK

! Test 2: Get gives the constant value at the boundary DOFs
BLOCK
  INTEGER(I4B) :: nodeNum(20), nrow, ncol
  REAL(DFP) :: nodalValue(20, 2)

  CALL obj%Get(fedof=fedof, geofedof=geofedof, nodeNum=nodeNum, &
               nodalValue=nodalValue, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 1, "Get: nrow = 3, ncol = 1")
  CALL OK(ALL(ABS(nodalValue(1:3, 1) - 4.0_DFP) .LT. tol), "Get: values")
END BLOCK

! Test 3: SetNodalValueType changes the nodal value type only
BLOCK
  INTEGER(I4B) :: nodalValueType

  CALL obj%SetNodalValueType(fevaropt%space)
  CALL obj%GetParam(nodalValueType=nodalValueType)
  CALL OK(nodalValueType .EQ. fevaropt%space, &
          "SetNodalValueType: space")

  CALL obj%SetNodalValueType(fevaropt%constant)
  CALL obj%GetParam(nodalValueType=nodalValueType)
  CALL OK(nodalValueType .EQ. fevaropt%constant, &
          "SetNodalValueType: constant")
  CALL OK(ABS(obj%GetConstantNodalValue() - 4.0_DFP) .LT. tol, &
          "SetNodalValueType: value is kept")
END BLOCK

CALL obj%DEALLOCATE()
CALL boundary%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()
END PROGRAM main
