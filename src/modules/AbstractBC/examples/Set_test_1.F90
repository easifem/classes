!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set constant, space and space-time values of a boundary condition
!
! `AbstractBC_` is abstract, so the test uses its child `DirichletBC_`.
!
! square_3x2.h5 is the square [0, 10] x [0, 10] with two Quadrangle4
! cells. The boundary is line 1, the bottom edge, with nodes 1, 5, 2.
! The space is H1 Lagrange of order 1, so the boundary has three DOFs,
! one at each node.
!
! The tests check that:
!
! - Set(constantNodalValue) gives this value at every boundary DOF, and
!   GetConstantNodalValue returns it,
! - Set(spaceNodalValue) gives one value for each boundary DOF, in the
!   order of the DOFs returned by Get,
! - Set(spaceTimeNodalValue) gives one column for each time node.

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
INTEGER(I4B) :: nodeNum(20), nrow, ncol
REAL(DFP) :: nodalValue(20, 4)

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

! Test 1: constant value
BLOCK
  CALL obj%Initiate(boundary=boundary, dom=dom, &
                    nodalValueType=fevaropt%constant)
  CALL obj%Set(constantNodalValue=2.5_DFP)

  CALL OK(ABS(obj%GetConstantNodalValue() - 2.5_DFP) .LT. tol, &
          "constant: GetConstantNodalValue")

  CALL obj%Get(fedof=fedof, geofedof=geofedof, nodeNum=nodeNum, &
               nodalValue=nodalValue, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 1, "constant: nrow = 3, ncol = 1")
  CALL OK(ALL(ABS(nodalValue(1:3, 1) - 2.5_DFP) .LT. tol), &
          "constant: value at each DOF")
  CALL OK(IsBottomDOF(nodeNum(1:3)), "constant: DOFs of nodes 1, 5, 2")
END BLOCK

! Test 2: space value, one value for each boundary DOF
BLOCK
  REAL(DFP), PARAMETER :: want(3) = [10.0_DFP, 20.0_DFP, 30.0_DFP]

  CALL obj%Initiate(boundary=boundary, dom=dom, &
                    nodalValueType=fevaropt%space)
  CALL obj%Set(spaceNodalValue=want)

  CALL obj%Get(fedof=fedof, geofedof=geofedof, nodeNum=nodeNum, &
               nodalValue=nodalValue, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 1, "space: nrow = 3, ncol = 1")
  CALL OK(ALL(ABS(nodalValue(1:3, 1) - want) .LT. tol), &
          "space: values in the order of the DOFs")
END BLOCK

! Test 3: space-time value, one column for each time node
BLOCK
  REAL(DFP) :: want(3, 2)

  want(:, 1) = [1.0_DFP, 2.0_DFP, 3.0_DFP]
  want(:, 2) = [4.0_DFP, 5.0_DFP, 6.0_DFP]

  CALL obj%Initiate(boundary=boundary, dom=dom, &
                    nodalValueType=fevaropt%spaceTime)
  CALL obj%Set(spaceTimeNodalValue=want)

  CALL obj%Get(fedof=fedof, geofedof=geofedof, nodeNum=nodeNum, &
               nodalValue=nodalValue, nrow=nrow, ncol=ncol)
  CALL OK(nrow .EQ. 3 .AND. ncol .EQ. 2, "spaceTime: nrow = 3, ncol = 2")
  CALL OK(ALL(ABS(nodalValue(1:3, 1:2) - want) .LT. tol), &
          "spaceTime: values")
END BLOCK

CALL obj%DEALLOCATE()
CALL boundary%DEALLOCATE()
CALL fedof%DEALLOCATE()
CALL geofedof%DEALLOCATE()
CALL dom%DEALLOCATE()

CONTAINS

! True if dofs are the vertex DOFs of nodes 1, 5 and 2 in any order.
! For H1 Lagrange of order 1 the vertex DOF is the node number.
FUNCTION IsBottomDOF(dofs) RESULT(ans)
  INTEGER(I4B), INTENT(IN) :: dofs(3)
  LOGICAL(LGT) :: ans
  ans = ANY(dofs .EQ. 1) .AND. ANY(dofs .EQ. 5) .AND. ANY(dofs .EQ. 2)
END FUNCTION IsBottomDOF

END PROGRAM main
