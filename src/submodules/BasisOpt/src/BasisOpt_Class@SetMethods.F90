! This program is a part of EASIFEM library
! Expandable And Scalable Infrastructure for Finite Element Methods
! htttps://www.easifem.com
!
! This program is free software: you can redistribute it and/or modify
! it under the terms of the GNU General Public License as published by
! the Free Software Foundation, either version 3 of the License, or
! (at your option) any later version.
!
! This program is distributed in the hope that it will be useful,
! but WITHOUT ANY WARRANTY; without even the implied warranty of
! MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
! GNU General Public License for more details.
!
! You should have received a copy of the GNU General Public License
! along with this program.  If not, see <https: //www.gnu.org/licenses/>
!

SUBMODULE(BasisOpt_Class) SetMethods
USE BasisOptUtility, ONLY: SetIntegerType
USE Display_Method, ONLY: ToString
USE HierarchicalPolynomialUtility, ONLY: HierarchicalDOF
USE InputUtility, ONLY: Input
USE LagrangePolynomialUtility, ONLY: LagrangeDOF
USE ReverseUtility, ONLY: Reverse
IMPLICIT NONE

#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: modName = &
                           "BasisOpt_Class@SetMethods.F90"
#endif

CONTAINS

!----------------------------------------------------------------------------
!                                                                 SetTotalDOF
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetTotalDOF
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetTotalDOF()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%tdof = tdof

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_SetTotalDOF

!----------------------------------------------------------------------------
!                                                                    SetParam
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetParam
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetParam()"
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! The Lagrange coefficients depend on these options
isok = PRESENT(order) .OR. PRESENT(anisoOrder) .OR. &
       PRESENT(isAnisotropicOrder) .OR. PRESENT(ipType) .OR. &
       PRESENT(basisType) .OR. PRESENT(alpha) .OR. PRESENT(beta) .OR. &
       PRESENT(lambda) .OR. PRESENT(xidim) .OR. PRESENT(topoType) .OR. &
       PRESENT(refElemDomain) .OR. PRESENT(refelemCoord)
IF (isok) obj%firstCall = math%yes

IF (PRESENT(nsd)) obj%nsd = nsd
IF (PRESENT(xidim)) obj%xidim = xidim
IF (PRESENT(refelemCoord)) obj%refelemCoord = refelemCoord
IF (PRESENT(order)) obj%order = order
IF (PRESENT(anisoOrder)) obj%anisoOrder = anisoOrder
IF (PRESENT(edgeOrder)) obj%edgeOrder(1:SIZE(edgeOrder)) = edgeOrder
IF (PRESENT(faceOrder)) THEN
  obj%faceOrder(1:3, 1:SIZE(faceOrder, 2)) = faceOrder(1:3, :)
END IF
IF (PRESENT(cellOrder)) obj%cellOrder(1:SIZE(cellOrder)) = cellOrder
IF (PRESENT(feType)) obj%feType = feType
IF (PRESENT(elemType)) obj%elemType = elemType
IF (PRESENT(topoType)) obj%topoType = topoType
IF (PRESENT(elemIndx)) obj%elemIndx = elemIndx
IF (PRESENT(ipType)) obj%ipType = ipType
IF (PRESENT(dofType)) obj%dofType = dofType
IF (PRESENT(transformType)) obj%transformType = transformType

#ifdef DEBUG_VER
IF (PRESENT(baseInterpolation)) THEN
  isok = LEN(baseInterpolation) .GE. 4
  CALL AssertError1(isok, myName, &
                    "baseInterpolation should have 4 letters or more, "// &
                    "but it is "//baseInterpolation)
END IF
IF (PRESENT(baseContinuity)) THEN
  isok = LEN(baseContinuity) .GE. 2
  CALL AssertError1(isok, myName, &
                    "baseContinuity should have 2 letters or more, "// &
                    "but it is "//baseContinuity)
END IF
#endif

IF (PRESENT(baseContinuity)) obj%baseContinuity = baseContinuity(1:2)
IF (PRESENT(baseInterpolation)) obj%baseInterpolation = baseInterpolation(1:4)
IF (PRESENT(refElemDomain)) obj%refElemDomain = refElemDomain(1:1)

IF (PRESENT(isIsotropicOrder)) obj%isIsotropicOrder = isIsotropicOrder
IF (PRESENT(isAnisotropicOrder)) obj%isAnisotropicOrder = isAnisotropicOrder
IF (PRESENT(isEdgeOrder)) obj%isEdgeOrder = isEdgeOrder
IF (PRESENT(isFaceOrder)) obj%isFaceOrder = isFaceOrder
IF (PRESENT(isCellOrder)) obj%isCellOrder = isCellOrder
IF (PRESENT(isBrokenSpace)) obj%isBrokenSpace = isBrokenSpace

IF (PRESENT(tEdgeOrder)) obj%tEdgeOrder = tEdgeOrder
IF (PRESENT(tFaceOrder)) obj%tFaceOrder = tFaceOrder
IF (PRESENT(tCellOrder)) obj%tCellOrder = tCellOrder

IF (PRESENT(basisType)) obj%basisType = basisType
IF (PRESENT(alpha)) obj%alpha = alpha
IF (PRESENT(beta)) obj%beta = beta
IF (PRESENT(lambda)) obj%lambda = lambda

CALL obj%quadOpt%SetParam( &
  isHomogeneous=quadratureIsHomogeneous, quadratureType=quadratureType, &
  quadratureType1=quadratureType1, quadratureType2=quadratureType2, &
  quadratureType3=quadratureType3, order=quadratureOrder, &
  order1=quadratureOrder1, order2=quadratureOrder2, &
  order3=quadratureOrder3, nips=quadratureNips, nips1=quadratureNips1, &
  nips2=quadratureNips2, nips3=quadratureNips3, alpha=quadratureAlpha, &
  alpha1=quadratureAlpha1, alpha2=quadratureAlpha2, &
  alpha3=quadratureAlpha3, beta=quadratureBeta, beta1=quadratureBeta1, &
  beta2=quadratureBeta2, beta3=quadratureBeta3, lambda=quadratureLambda, &
  lambda1=quadratureLambda1, lambda2=quadratureLambda2, &
  lambda3=quadratureLambda3, nsd=nsd, topoType=topoType, &
  isOrder=quadratureIsOrder, isNips=quadratureIsNips, xidim=xidim, &
  refelemDomain=refelemDomain, refelemCoord=refelemCoord)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_SetParam

!----------------------------------------------------------------------------
!                                                         SetCellOrientation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetCellOrientation
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetCellOrientation()"
INTEGER(I4B) :: tsize
LOGICAL(LGT) :: errCheck0
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

! We do not fix orientation for broken spaces
IF (obj%isBrokenSpace) THEN
  obj%isCellOrient = math%no
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

#ifdef DEBUG_VER
errCheck0 = Input(option=errCheck, default=.FALSE.)

IF (errCheck0) THEN
  isok = PRESENT(cellOrient)
  CALL AssertError1(isok, myName, "cellOrient is not present")

  isok = PRESENT(tCell)
  CALL AssertError1(isok, myName, "tCell is not present")

  tsize = SIZE(cellOrient)
  isok = tCell .LE. tsize
  CALL AssertError1(isok, myName, &
                    "size of cellOrient is not enough. tCell = "// &
                    ToString(tCell)//", size(cellOrient) = "// &
                    ToString(tsize))
END IF
#endif

isok = PRESENT(tCell)
IF (isok) obj%tCellOrder = tCell

obj%isCellOrient = PRESENT(cellOrient)
IF (obj%isCellOrient) THEN
  CALL SetIntegerType(a=obj%cellOrient, n=obj%tCellOrder, b=cellOrient)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetCellOrientation

!----------------------------------------------------------------------------
!                                                         SetFaceOrientation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetFaceOrientation
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetFaceOrientation()"
INTEGER(I4B) :: tsize
LOGICAL(LGT) :: errCheck0
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%isBrokenSpace) THEN
  obj%isFaceOrient = math%no
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

#ifdef DEBUG_VER
errCheck0 = Input(option=errCheck, default=.FALSE.)
errCheck0 = errCheck0 .AND. (obj%xidim .GE. 2)

IF (errCheck0) THEN
  isok = PRESENT(tFace)
  CALL AssertError1(isok, myName, "tFace is not present")

  isok = PRESENT(faceOrient)
  CALL AssertError1(isok, myName, "faceOrient is not present")

  tsize = SIZE(faceOrient, 1)
  isok = tsize .EQ. 3
  CALL AssertError1(isok, myName, &
                    "rowsize in faceOrient should be 3.  but size(faceOrient,1) = "// &
                    ToString(tsize))

  tsize = SIZE(faceOrient, 2)
  isok = tsize .GE. tFace
  CALL AssertError1(isok, myName, &
                    "colsize in faceOrient is not enough. tFace = "// &
                    ToString(tFace)//", size(faceOrient, 2) = "// &
                    ToString(tsize))
END IF
#endif

obj%isFaceOrient = PRESENT(faceOrient)
isok = PRESENT(tFace)
IF (isok) obj%tFaceOrder = tFace

IF (obj%isFaceOrient) CALL SetIntegerType(a=obj%faceOrient, b=faceOrient, &
                                          nrow=3, ncol=obj%tFaceOrder)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetFaceOrientation

!----------------------------------------------------------------------------
!                                                         SetEdgeOrientation
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetEdgeOrientation
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetEdgeOrientation()"
INTEGER(I4B) :: tsize
LOGICAL(LGT) :: errCheck0
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%isBrokenSpace) THEN
  obj%isEdgeOrient = math%no
#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

#ifdef DEBUG_VER
errCheck0 = Input(option=errCheck, default=.FALSE.)
errCheck0 = errCheck0 .AND. (obj%xidim .GE. 3)

IF (errCheck0) THEN
  isok = PRESENT(edgeOrient)
  CALL AssertError1(isok, myName, "edgeOrient is not present")

  isok = PRESENT(tedge)
  CALL AssertError1(isok, myName, "tedge is not present")

  tsize = SIZE(edgeOrient)
  isok = tsize .GE. tedge
  CALL AssertError1(isok, myName, &
                    "size of edgeOrient is not enough. tedge = "// &
                    ToString(tedge)//", size(edgeOrient) = "// &
                    ToString(tsize))
END IF
#endif

isok = PRESENT(tEdge)
IF (isok) obj%tEdgeOrder = tEdge

obj%isEdgeOrient = PRESENT(edgeOrient)
IF (obj%isEdgeOrient) THEN
  CALL SetIntegerType(a=obj%edgeOrient, n=obj%tEdgeOrder, b=edgeOrient)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetEdgeOrientation

!----------------------------------------------------------------------------
!                                                               SetCellOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetCellOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetCellOrder()"
INTEGER(I4B) :: tsize
LOGICAL(LGT) :: errCheck0
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
errCheck0 = Input(option=errCheck, default=.FALSE.)

IF (errCheck0) THEN
  isok = PRESENT(cellOrder)
  CALL AssertError1(isok, myName, "cellOrder is not present")

  isok = PRESENT(tCell)
  CALL AssertError1(isok, myName, "tCell is not present")

  tsize = SIZE(cellOrder)
  isok = tCell .LE. tsize
  CALL AssertError1(isok, myName, &
                    "size of cellOrder is not enough. tCell = "// &
                    ToString(tCell)//", size(cellOrder) = "// &
                    ToString(tsize))
END IF
#endif

isok = PRESENT(tCell)
IF (isok) obj%tCellOrder = tCell

obj%isCellOrder = PRESENT(cellOrder)
IF (obj%isCellOrder) THEN
  CALL SetIntegerType(a=obj%cellOrder, n=obj%tCellOrder, b=cellOrder)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetCellOrder

!----------------------------------------------------------------------------
!                                                               SetFaceOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetFaceOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetFaceOrder()"
INTEGER(I4B) :: tsize
LOGICAL(LGT) :: errCheck0
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
errCheck0 = Input(option=errCheck, default=.FALSE.)
errCheck0 = errCheck0 .AND. (obj%xidim .GE. 2)

IF (errCheck0) THEN
  isok = PRESENT(tFace)
  CALL AssertError1(isok, myName, "tFace is not present")

  isok = PRESENT(faceOrder)
  CALL AssertError1(isok, myName, "faceOrder is not present")

  tsize = SIZE(faceOrder, 1)
  isok = tsize .EQ. 3
  CALL AssertError1(isok, myName, &
                    "rowsize in faceOrder should be 3.  but size(faceOrder,1) = "// &
                    ToString(tsize))

  tsize = SIZE(faceOrder, 2)
  isok = tsize .GE. tFace
  CALL AssertError1(isok, myName, &
                    "colsize in faceOrder is not enough. tFace = "// &
                    ToString(tFace)//", size(faceOrder, 2) = "// &
                    ToString(tsize))
END IF
#endif

isok = PRESENT(tFace)
IF (isok) obj%tFaceOrder = tFace

obj%isFaceOrder = PRESENT(faceOrder)
IF (obj%isFaceOrder) THEN
  CALL SetIntegerType(a=obj%faceOrder, b=faceOrder, nrow=3, &
                      ncol=obj%tFaceOrder)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetFaceOrder

!----------------------------------------------------------------------------
!                                                               SetEdgeOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetEdgeOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetEdgeOrder()"
INTEGER(I4B) :: tsize
LOGICAL(LGT) :: errCheck0
#endif

LOGICAL(LGT) :: isok

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
errCheck0 = Input(option=errCheck, default=.FALSE.)
errCheck0 = errCheck0 .AND. (obj%xidim .GE. 3)

IF (errCheck0) THEN
  isok = PRESENT(edgeOrder)
  CALL AssertError1(isok, myName, "edgeOrder is not present")

  isok = PRESENT(tEdge)
  CALL AssertError1(isok, myName, "tEdge is not present")

  tsize = SIZE(edgeOrder)
  isok = tsize .GE. tEdge
  CALL AssertError1(isok, myName, &
                    "size of edgeOrder is not enough. tEdge = "// &
                    ToString(tEdge)//", size(edgeOrder) = "// &
                    ToString(tsize))
END IF
#endif

obj%isEdgeOrder = PRESENT(edgeOrder)
isok = PRESENT(tEdge)
IF (isok) obj%tEdgeOrder = tEdge

IF (obj%isEdgeOrder) CALL SetIntegerType(a=obj%edgeOrder, n=obj%tEdgeOrder, &
                                         b=edgeOrder)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetEdgeOrder

!----------------------------------------------------------------------------
!                                                          SetIsotropicOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetIsotropicOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetIsotropicOrder()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

obj%isIsotropicOrder = PRESENT(order)
IF (obj%isIsotropicOrder) THEN
  CALL obj%ResetAnisotropicOrder()
  ! Element loops set the same order again, so keep coeff in that case
  IF (obj%order .NE. order) obj%firstCall = math%yes
  obj%order = order
  obj%tdof = LagrangeDOF(order=obj%order, elemType=obj%topoType)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetIsotropicOrder

!----------------------------------------------------------------------------
!                                                        SetAnisotropicOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetAnisotropicOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetAnisotropicOrder()"
#endif

INTEGER(I4B) :: oldOrder(3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%isAnisotropicOrder .NEQV. PRESENT(anisoOrder)) THEN
  obj%firstCall = math%yes
END IF

obj%isAnisotropicOrder = PRESENT(anisoOrder)
IF (obj%isAnisotropicOrder) THEN
  CALL obj%ResetIsotropicOrder()
  oldOrder = obj%anisoOrder
  CALL SetIntegerType(a=obj%anisoOrder, b=anisoOrder, n=obj%xidim)
  IF (ANY(obj%anisoOrder .NE. oldOrder)) obj%firstCall = math%yes
  obj%tdof = LagrangeDOF( &
             p=obj%anisoOrder(1), q=obj%anisoOrder(2), r=obj%anisoOrder(3), &
             elemType=obj%topoType)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE obj_SetAnisotropicOrder

!----------------------------------------------------------------------------
!                                                                   SetOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_SetOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_SetOrder()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

SELECT CASE (obj%baseInterpolation(1:1))
CASE ("L")
  ! Lagrange
  CALL obj%SetCellOrientation(cellOrient=cellOrient, tCell=tCell, &
                              errCheck=.FALSE.)

  CALL obj%SetFaceOrientation(faceOrient=faceOrient, tFace=tFace, &
                              errCheck=.FALSE.)

  CALL obj%SetEdgeOrientation(edgeOrient=edgeOrient, tEdge=tEdge, &
                              errCheck=.FALSE.)

  CALL obj%SetIsotropicOrder(order=order, errCheck=errCheck)

  CALL obj%SetAnisotropicOrder(anisoOrder=anisoOrder, errCheck=errCheck)

CASE ("H")
  ! Hierarchical
  CALL obj%SetCellOrientation(cellOrient=cellOrient, tCell=tCell, &
                              errCheck=errCheck)

  CALL obj%SetFaceOrientation(faceOrient=faceOrient, tFace=tFace, &
                              errCheck=errCheck)

  CALL obj%SetEdgeOrientation(edgeOrient=edgeOrient, tEdge=tEdge, &
                              errCheck=errCheck)

  CALL obj%SetCellOrder(cellOrder=cellOrder, tCell=tCell, errCheck=errCheck)
  CALL obj%SetFaceOrder(faceOrder=faceOrder, tFace=tFace, errCheck=errCheck)
  CALL obj%SetEdgeOrder(edgeOrder=edgeOrder, tEdge=tEdge, errCheck=errCheck)

  obj%tdof = HierarchicalDOF(elemType=obj%topoType, cellOrder=obj%cellOrder, &
                             faceOrder=obj%faceOrder, edgeOrder=obj%edgeOrder)

CASE DEFAULT
#ifdef DEBUG_VER
  CALL AssertError1(.FALSE., myName, &
                    'No case found for baseInterpolation.')
#endif

END SELECT

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_SetOrder

!----------------------------------------------------------------------------
!                                                       ResetIsotropicOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ResetIsotropicOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ResetIsotropicOrder()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%order .NE. TypeBasisOpt%order) obj%firstCall = math%yes
obj%isIsotropicOrder = TypeBasisOpt%isIsotropicOrder
obj%order = TypeBasisOpt%order

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_ResetIsotropicOrder

!----------------------------------------------------------------------------
!                                                       ResetAnisotropicOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE obj_ResetAnisotropicOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "obj_ResetAnisotropicOrder()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%isAnisotropicOrder) obj%firstCall = math%yes
obj%isAnisotropicOrder = TypeBasisOpt%isAnisotropicOrder
obj%anisoOrder = TypeBasisOpt%anisoOrder

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif

END PROCEDURE obj_ResetAnisotropicOrder

!----------------------------------------------------------------------------
!                                                    Line_SetQuadratureOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE Line_SetQuadratureOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Line_SetQuadratureOrder()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%quadOpt%Line_SetOrder(order=order)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Line_SetQuadratureOrder

!----------------------------------------------------------------------------
!                                                 Triangle_SetQuadratureOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_SetQuadratureOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Triangle_SetQuadratureOrder()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%quadOpt%Triangle_SetOrder(order=order)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Triangle_SetQuadratureOrder

!----------------------------------------------------------------------------
!                                              Tetrahedron_SetQuadratureOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE Tetrahedron_SetQuadratureOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Tetrahedron_SetQuadratureOrder()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%quadOpt%Tetrahedron_SetOrder(order=order)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Tetrahedron_SetQuadratureOrder

!----------------------------------------------------------------------------
!                                               Hexahedron_SetQuadratureOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE Hexahedron_SetQuadratureOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Hexahedron_SetQuadratureOrder()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%quadOpt%Hexahedron_SetOrder(order=order, order1=order1, &
                                     order2=order2, order3=order3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Hexahedron_SetQuadratureOrder

!----------------------------------------------------------------------------
!                                               Quadrangle_SetQuadratureOrder
!----------------------------------------------------------------------------

MODULE PROCEDURE Quadrangle_SetQuadratureOrder
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Quadrangle_SetQuadratureOrder()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%quadOpt%Quadrangle_SetOrder(order=order, order1=order1, &
                                     order2=order2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Quadrangle_SetQuadratureOrder

!----------------------------------------------------------------------------
!                                                     Line_SetQuadratureType
!----------------------------------------------------------------------------

MODULE PROCEDURE Line_SetQuadratureType
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Line_SetQuadratureType()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%quadOpt%Line_SetQuadratureType(quadratureType=quadratureType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Line_SetQuadratureType

!----------------------------------------------------------------------------
!                                                 Triangle_SetQuadratureType
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_SetQuadratureType
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Triangle_SetQuadratureType()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%quadOpt%Triangle_SetQuadratureType(quadratureType=quadratureType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Triangle_SetQuadratureType

!----------------------------------------------------------------------------
!                                               Tetrahedron_SetQuadratureType
!----------------------------------------------------------------------------

MODULE PROCEDURE Tetrahedron_SetQuadratureType
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Tetrahedron_SetQuadratureType()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%quadOpt%Tetrahedron_SetQuadratureType(quadratureType=quadratureType)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Tetrahedron_SetQuadratureType

!----------------------------------------------------------------------------
!                                                Hexahedron_SetQuadratureType
!----------------------------------------------------------------------------

MODULE PROCEDURE Hexahedron_SetQuadratureType
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Hexahedron_SetQuadratureType()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%quadOpt%Hexahedron_SetQuadratureType( &
  quadratureType=quadratureType, quadratureType1=quadratureType1, &
  quadratureType2=quadratureType2, quadratureType3=quadratureType3)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Hexahedron_SetQuadratureType

!----------------------------------------------------------------------------
!                                                Quadrangle_SetQuadratureType
!----------------------------------------------------------------------------

MODULE PROCEDURE Quadrangle_SetQuadratureType
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Quadrangle_SetQuadratureType()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

CALL obj%quadOpt%Quadrangle_SetQuadratureType( &
  quadratureType=quadratureType, quadratureType1=quadratureType1, &
  quadratureType2=quadratureType2)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Quadrangle_SetQuadratureType

!----------------------------------------------------------------------------
!                                                  Quadrangle_FixOrientNptrs
!----------------------------------------------------------------------------

MODULE PROCEDURE Quadrangle_FixOrientOfNptrs
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Quadrangle_FixOrientOfNptrs()"
#endif

LOGICAL(LGT) :: isok
INTEGER(I4B) :: n1, n2, p, q

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

p = MERGE(obj%anisoOrder(1), obj%order, obj%isAnisotropicOrder)
q = MERGE(obj%anisoOrder(2), obj%order, obj%isAnisotropicOrder)

! If p or q is zero, there are no vertex and edge nodes
isok = (MAX(p, q) .GT. math%two_i) .AND. (MIN(p, q) .GT. math%zero_i) &
       .AND. obj%isFaceOrient

IF (.NOT. isok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Nothing to do here.')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

n1 = 1
n2 = 4

! Edge-1: 1 --> 2
n1 = n2 + 1
n2 = n2 + p - 1
isok = obj%faceOrient(1, 1) .EQ. math%minus_one_i
IF (isok) THEN
  CALL Reverse(ans=nptrs, n1=n1, n2=n2)
END IF

! Edge-2: 2 --> 3
n1 = n2 + 1
n2 = n2 + q - 1
isok = obj%faceOrient(1, 2) .EQ. math%minus_one_i
IF (isok) THEN
  CALL Reverse(ans=nptrs, n1=n1, n2=n2)
END IF

! Edge-3: 3 --> 4
n1 = n2 + 1
n2 = n2 + p - 1
isok = obj%faceOrient(1, 3) .EQ. math%minus_one_i
IF (isok) THEN
  CALL Reverse(ans=nptrs, n1=n1, n2=n2)
END IF

! Edge-4: 4 --> 1
n1 = n2 + 1
n2 = n2 + q - 1
isok = obj%faceOrient(1, 4) .EQ. math%minus_one_i
IF (isok) THEN
  CALL Reverse(ans=nptrs, n1=n1, n2=n2)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Quadrangle_FixOrientOfNptrs

!----------------------------------------------------------------------------
!                                                    Triangle_FixOrientNptrs
!----------------------------------------------------------------------------

MODULE PROCEDURE Triangle_FixOrientOfNptrs
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Triangle_FixOrientOfNptrs()"
#endif

LOGICAL(LGT) :: isok
INTEGER(I4B) :: n1, n2, order

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

order = MERGE(obj%anisoOrder(1), obj%order, obj%isAnisotropicOrder)
isok = (order .GT. math%two_i) .AND. obj%isFaceOrient

IF (.NOT. isok) THEN
#ifdef DEBUG_VER
  CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                    'Nothing to do here.')
#endif

#ifdef DEBUG_VER
  CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                          '[END] ')
#endif
  RETURN
END IF

n1 = 1
n2 = 3

! Edge-1: 1 --> 2
n1 = n2 + 1
n2 = n2 + order - 1
isok = obj%faceOrient(1, 1) .EQ. math%minus_one_i
IF (isok) THEN
  CALL Reverse(ans=nptrs, n1=n1, n2=n2)
END IF

! Edge-2: 2 --> 3
n1 = n2 + 1
n2 = n2 + order - 1
isok = obj%faceOrient(1, 2) .EQ. math%minus_one_i
IF (isok) THEN
  CALL Reverse(ans=nptrs, n1=n1, n2=n2)
END IF

! Edge-3: 3 --> 1
n1 = n2 + 1
n2 = n2 + order - 1
isok = obj%faceOrient(1, 3) .EQ. math%minus_one_i
IF (isok) THEN
  CALL Reverse(ans=nptrs, n1=n1, n2=n2)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Triangle_FixOrientOfNptrs

!----------------------------------------------------------------------------
!                                               Tetrahedron_FixOrientOfNptrs
!----------------------------------------------------------------------------

MODULE PROCEDURE Tetrahedron_FixOrientOfNptrs
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Tetrahedron_FixOrientOfNptrs()"
#endif

LOGICAL(LGT) :: isok
INTEGER(I4B) :: n1, n2, order, iedge, iface, nIn
INTEGER(I4B), ALLOCATABLE :: perm(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

order = MERGE(obj%anisoOrder(1), obj%order, obj%isAnisotropicOrder)

isok = (order .GT. math%two_i) .AND. obj%isEdgeOrient

! Edges 1-2, 1-3, 1-4, 2-3, 2-4 and 3-4 follow the four vertices
IF (isok) THEN
  n2 = 4
  DO iedge = 1, 6
    n1 = n2 + 1
    n2 = n2 + order - 1
    isok = obj%edgeOrient(iedge) .EQ. math%minus_one_i
    IF (isok) THEN
      CALL Reverse(ans=nptrs, n1=n1, n2=n2)
    END IF
  END DO
END IF

! The interior nodes of the four faces follow the edges
isok = (order .GT. 3_I4B) .AND. obj%isFaceOrient
IF (isok) THEN
  ALLOCATE (perm((order - 1) * (order - 2) / 2))
  n2 = 4 + 6 * (order - 1)
  DO iface = 1, 4
    CALL obj%TetrahedronH1LagFE_GetFacePermutation( &
      localFaceNumber=iface, ans=perm, tsize=nIn)
    n1 = n2
    n2 = n2 + nIn
    ! local node perm(k) holds global face DOF k
    nptrs(n1 + perm(1:nIn)) = nptrs(n1 + 1:n2)
  END DO
  DEALLOCATE (perm)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Tetrahedron_FixOrientOfNptrs

!----------------------------------------------------------------------------
!                                                 Hexahedron_FixOrientOfNptrs
!----------------------------------------------------------------------------

MODULE PROCEDURE Hexahedron_FixOrientOfNptrs
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Hexahedron_FixOrientOfNptrs()"
#endif

! Cell direction of each edge, in the order of EdgeConnectivity_Hexahedron
INTEGER(I4B), PARAMETER :: edgeAxis(12) = [1, 2, 3, 2, 3, 1, 3, 3, 1, 2, &
                                           2, 1]
LOGICAL(LGT) :: isok
INTEGER(I4B) :: n1, n2, ord(3), iedge, iface, nIn
INTEGER(I4B), ALLOCATABLE :: perm(:)

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

IF (obj%isAnisotropicOrder) THEN
  ord = obj%anisoOrder(1:3)
ELSE
  ord = obj%order
END IF

! If an order is zero, there are no vertex and edge nodes
isok = (MAXVAL(ord) .GT. math%two_i) .AND. (MINVAL(ord) .GT. math%zero_i) &
       .AND. obj%isEdgeOrient

! The edges follow the eight vertices
IF (isok) THEN
  n2 = 8
  DO iedge = 1, 12
    n1 = n2 + 1
    n2 = n2 + ord(edgeAxis(iedge)) - 1
    isok = obj%edgeOrient(iedge) .EQ. math%minus_one_i
    IF (isok) THEN
      CALL Reverse(ans=nptrs, n1=n1, n2=n2)
    END IF
  END DO
END IF

! The interior nodes of the six faces follow the edges. Four edges run
! along each direction.
isok = (MAXVAL(ord) .GT. math%two_i) .AND. (MINVAL(ord) .GT. math%zero_i) &
       .AND. obj%isFaceOrient
IF (isok) THEN
  ALLOCATE (perm((MAXVAL(ord) - 1)**2))
  n2 = 8 + 4 * (SUM(ord) - 3)
  DO iface = 1, 6
    CALL obj%HexahedronH1LagFE_GetFacePermutation( &
      localFaceNumber=iface, ans=perm, tsize=nIn)
    n1 = n2
    n2 = n2 + nIn
    ! local node perm(k) holds global face DOF k
    nptrs(n1 + perm(1:nIn)) = nptrs(n1 + 1:n2)
  END DO
  DEALLOCATE (perm)
END IF

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Hexahedron_FixOrientOfNptrs

!----------------------------------------------------------------------------
!                                                        Line_FixOrientNptrs
!----------------------------------------------------------------------------

MODULE PROCEDURE Line_FixOrientOfNptrs
#ifdef DEBUG_VER
CHARACTER(*), PARAMETER :: myName = "Line_FixOrientOfNptrs()"
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[START] ')
#endif

#ifdef DEBUG_VER
CALL e%RaiseDebug(modName//'::'//myName//' - '// &
                  'Nothing to do here.')
#endif

#ifdef DEBUG_VER
CALL e%RaiseInformation(modName//'::'//myName//' - '// &
                        '[END] ')
#endif
END PROCEDURE Line_FixOrientOfNptrs

!----------------------------------------------------------------------------
!                                                              Include error
!----------------------------------------------------------------------------

#include "../../include/errors.F90"

END SUBMODULE SetMethods
