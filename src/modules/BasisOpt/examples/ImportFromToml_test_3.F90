!> author: Vikas Sharma, Ph. D.
! date: 2026-12-16
! summary: ImportFromToml reads the orders and orientations

PROGRAM main
USE BaseType, ONLY: ElemShapeData_
USE BaseType, ONLY: math => TypeMathOpt
USE BaseType, ONLY: QuadraturePoint_
USE BaseType, ONLY: TypeElemNameOpt
USE BasisOpt_Class, ONLY: BasisOpt_
USE ExceptionHandler_Class, ONLY: e
USE GlobalData, ONLY: DFP
USE GlobalData, ONLY: I4B
USE QuadraturePoint_Method, ONLY: QuadraturePoint_Initiate => Initiate
USE Test_Method, ONLY: OK
IMPLICIT NONE
CHARACTER(*), PARAMETER :: filename = "BasisOpt_ImportFromToml_test_3.toml"
CHARACTER(*), PARAMETER :: lagrange = 'baseInterpolation = "Lagrange"'
CHARACTER(*), PARAMETER :: hierarchy = 'baseInterpolation = "Hierarchy"'
REAL(DFP), PARAMETER :: tol = 1.0E-10_DFP
TYPE(BasisOpt_) :: obj
INTEGER(I4B) :: unitno, order, anisoOrder(3), faceOrder(3, 6), nrow, ncol

CALL e%SetQuietMode(math%yes)

OPEN (NEWUNIT=unitno, FILE=filename, STATUS="replace", ACTION="write")
WRITE (unitno, '(A)') '[isotropic]', lagrange, 'order = 2'
WRITE (unitno, '(A)') '[anisotropic]', lagrange, 'anisoOrder = [2, 3]'
WRITE (unitno, '(A)') '[eachElement]', lagrange, 'order = [1, 2, 1, 2]'
WRITE (unitno, '(A)') '[noOrder]', lagrange
WRITE (unitno, '(A)') '[oneValue]', hierarchy, 'cellOrder = 3', &
  'faceOrder = 3'
WRITE (unitno, '(A)') '[eachFace]', hierarchy, 'cellOrder = 1', &
  'faceOrder = [[1], [2], [3]]'
WRITE (unitno, '(A)') '[positive]', hierarchy, 'cellOrder = 3', &
  'cellOrient = 1'
WRITE (unitno, '(A)') '[negative]', hierarchy, 'cellOrder = 3', &
  'cellOrient = -1'
CLOSE (unitno)

! Test 1: isotropic Lagrange order
CALL obj%ImportFromToml(tomlName="isotropic", filename=filename, &
                        elemType=TypeElemNameOpt%Triangle, nsd=2_I4B)
CALL obj%GetParam(order=order)
CALL OK(order .EQ. 2_I4B, "isotropic order")
CALL OK(obj%GetTotalDOF() .EQ. 6_I4B, "DOF count of the isotropic order")

! Test 2: anisotropic Lagrange order
CALL obj%ImportFromToml(tomlName="anisotropic", filename=filename, &
                        elemType=TypeElemNameOpt%Quadrangle, nsd=2_I4B)
CALL obj%GetParam(anisoOrder=anisoOrder)
CALL OK(ALL(anisoOrder(1:2) .EQ. [2_I4B, 3_I4B]), "anisotropic order")
CALL OK(obj%GetTotalDOF() .EQ. 12_I4B, "DOF count of the anisotropic order")

! Test 3: one order for each element belongs to FEDOF, so it is ignored
CALL obj%ImportFromToml(tomlName="eachElement", filename=filename, &
                        elemType=TypeElemNameOpt%Triangle, nsd=2_I4B)
CALL OK(obj%GetTotalDOF() .EQ. 0_I4B, "order array is ignored")

! Test 4: a table without orders, then SetOrder
CALL obj%ImportFromToml(tomlName="noOrder", filename=filename, &
                        elemType=TypeElemNameOpt%Triangle, nsd=2_I4B)
CALL OK(obj%GetTotalDOF() .EQ. 0_I4B, "no order in the table")
CALL obj%SetOrder(order=1_I4B)
CALL OK(obj%GetTotalDOF() .EQ. 3_I4B, "SetOrder after the import")

! Test 5: one value for all faces: 3 vertices, 3 * 2 edge modes, 1 cell mode
CALL obj%ImportFromToml(tomlName="oneValue", filename=filename, &
                        elemType=TypeElemNameOpt%Triangle, nsd=2_I4B)
CALL OK(obj%GetTotalDOF() .EQ. 10_I4B, "one hierarchical face order")

! Test 6: one value for each face: 3 vertices, 0 + 1 + 2 edge modes
CALL obj%ImportFromToml(tomlName="eachFace", filename=filename, &
                        elemType=TypeElemNameOpt%Triangle, nsd=2_I4B)
CALL obj%GetFaceOrder(ans=faceOrder, nrow=nrow, ncol=ncol)
CALL OK(ncol .EQ. 3_I4B, "number of faces")
CALL OK(ALL(faceOrder(1, 1:3) .EQ. [1_I4B, 2_I4B, 3_I4B]), "face orders")
CALL OK(obj%GetTotalDOF() .EQ. 6_I4B, "DOF count of the face orders")

! Test 7: the orientation changes the sign of the cubic mode only
BLOCK
  TYPE(ElemShapeData_) :: positive, negative
  TYPE(QuadraturePoint_) :: quad

  CALL QuadraturePoint_Initiate( &
    obj=quad, points=RESHAPE([0.3_DFP, 1.0_DFP], [2, 1]))

  CALL obj%ImportFromToml(tomlName="positive", filename=filename, &
                          elemType=TypeElemNameOpt%Line, nsd=1_I4B)
  CALL obj%LineH1HieFE_GetLocalElemShapeData(elemsd=positive, quad=quad)

  CALL obj%ImportFromToml(tomlName="negative", filename=filename, &
                          elemType=TypeElemNameOpt%Line, nsd=1_I4B)
  CALL obj%LineH1HieFE_GetLocalElemShapeData(elemsd=negative, quad=quad)

  CALL OK(positive%nns .EQ. 4_I4B, "cubic line")
  CALL OK(ABS(positive%N(4, 1)) .GT. tol, "cubic mode is not zero")
  CALL OK(ALL(ABS(positive%N(1:3, 1) - negative%N(1:3, 1)) .LT. tol), &
          "other modes do not change")
  CALL OK(ABS(positive%N(4, 1) + negative%N(4, 1)) .LT. tol, &
          "cubic mode changes its sign")
END BLOCK

CALL obj%DEALLOCATE()
OPEN (NEWUNIT=unitno, FILE=filename, STATUS="old", ACTION="read")
CLOSE (unitno, STATUS="delete")
END PROGRAM main
