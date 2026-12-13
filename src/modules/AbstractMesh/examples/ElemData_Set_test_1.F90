!> author: Vikas Sharma, Ph. D.
! date: 2026-12-13
! summary: Set the data of an element and read it back
!
! Elemdata_Set sets the data of one element. Here the element is
! element 13 of a mesh of Quadrangle4 elements, with nodes [1,5,9,7].
! Setting the name also sets the topology name. The getters return the
! numbers, the name, the topology, the state and the node lists.

PROGRAM main
  USE BaseType, ONLY: math => TypeMathOpt
  USE Elemdata_Class, ONLY: DOMAIN_BOUNDARY_ELEMENT
  USE Elemdata_Class, ONLY: Elemdata_
  USE Elemdata_Class, ONLY: Elemdata_Deallocate
  USE Elemdata_Class, ONLY: Elemdata_elementType
  USE Elemdata_Class, ONLY: Elemdata_GetCell
  USE Elemdata_Class, ONLY: Elemdata_GetGlobalNodes
  USE Elemdata_Class, ONLY: Elemdata_GetGlobalNodesPointer
  USE Elemdata_Class, ONLY: Elemdata_GetTotalEntities
  USE Elemdata_Class, ONLY: Elemdata_GetTotalGlobalNodes
  USE Elemdata_Class, ONLY: Elemdata_GetTotalGlobalVertexNodes
  USE Elemdata_Class, ONLY: Elemdata_GetVertex
  USE Elemdata_Class, ONLY: Elemdata_globalElemNum
  USE Elemdata_Class, ONLY: Elemdata_isActive
  USE Elemdata_Class, ONLY: Elemdata_IsBoundaryElement
  USE Elemdata_Class, ONLY: Elemdata_localElemNum
  USE Elemdata_Class, ONLY: Elemdata_meshID
  USE Elemdata_Class, ONLY: Elemdata_name
  USE Elemdata_Class, ONLY: Elemdata_Order
  USE Elemdata_Class, ONLY: Elemdata_Set
  USE Elemdata_Class, ONLY: Elemdata_topoIndx
  USE Elemdata_Class, ONLY: Elemdata_topoName
  USE Elemdata_Class, ONLY: INTERNAL_ELEMENT
  USE ExceptionHandler_Class, ONLY: e
  USE ExceptionHandler_Class, ONLY: EXCEPTION_INFORMATION
  USE GlobalData, ONLY: I4B
  USE GlobalData, ONLY: LGT
  USE GlobalData, ONLY: Quadrangle
  USE GlobalData, ONLY: Quadrangle4
  USE Test_Method, ONLY: OK

  IMPLICIT NONE

  TYPE(Elemdata_), TARGET :: obj

  CALL e%SetQuietMode(EXCEPTION_INFORMATION, math%yes)

  CALL Elemdata_Set(obj=obj, globalElemNum=13_I4B, localElemNum=1_I4B, &
                    elementType=DOMAIN_BOUNDARY_ELEMENT, &
                    globalNodes=[1, 5, 9, 7], name=Quadrangle4, &
                    isActive=.TRUE._LGT, meshID=2_I4B)

  ! Test 1: element numbers, state and mesh id
  BLOCK
    CALL OK(Elemdata_globalElemNum(obj) .EQ. 13_I4B, "globalElemNum")
    CALL OK(Elemdata_localElemNum(obj) .EQ. 1_I4B, "localElemNum")
    CALL OK(Elemdata_elementType(obj) .EQ. DOMAIN_BOUNDARY_ELEMENT, &
            "elementType")
    CALL OK(Elemdata_IsBoundaryElement(obj), "IsBoundaryElement")
    CALL OK(Elemdata_isActive(obj), "isActive")
    CALL OK(Elemdata_meshID(obj) .EQ. 2_I4B, "meshID")
    CALL OK(Elemdata_GetCell(obj, .TRUE._LGT) .EQ. 1_I4B, &
            "GetCell: local")
    CALL OK(Elemdata_GetCell(obj, .FALSE._LGT) .EQ. 13_I4B, &
            "GetCell: global")
  END BLOCK

  ! Test 2: name, topology and order
  BLOCK
    CALL OK(Elemdata_name(obj) .EQ. Quadrangle4, "name")
    CALL OK(Elemdata_topoName(obj) .EQ. Quadrangle, "topoName")
    CALL OK(Elemdata_topoIndx(obj) .EQ. 4_I4B, "topoIndx")
    CALL OK(Elemdata_Order(obj) .EQ. 1_I4B, "Order")
  END BLOCK

  ! Test 3: nodes of the element
  BLOCK
    INTEGER(I4B) :: buf(8), tsize, ent(4)
    INTEGER(I4B), POINTER :: ptr(:)
    CALL OK(Elemdata_GetTotalGlobalNodes(obj) .EQ. 4_I4B, &
            "GetTotalGlobalNodes")
    CALL OK(Elemdata_GetTotalGlobalVertexNodes(obj) .EQ. 4_I4B, &
            "GetTotalGlobalVertexNodes")
    CALL Elemdata_GetGlobalNodes(obj=obj, ans=buf, tsize=tsize)
    CALL OK(ALL(buf(1:tsize) .EQ. [1, 5, 9, 7]), "GetGlobalNodes")
    CALL OK(Elemdata_GetVertex(obj, 3_I4B) .EQ. 9_I4B, "GetVertex")
    ptr => Elemdata_GetGlobalNodesPointer(obj)
    CALL OK(ALL(ptr .EQ. [1, 5, 9, 7]), "GetGlobalNodesPointer")
    NULLIFY (ptr)
    CALL Elemdata_Set(obj=obj, globalEdges=[1, 2, 3, 4], &
                      globalFaces=[INTEGER(I4B) ::])
    ent = Elemdata_GetTotalEntities(obj)
    CALL OK(ALL(ent .EQ. [4, 4, 0, 1]), "GetTotalEntities")
  END BLOCK

  ! Test 4: Deallocate resets the element
  BLOCK
    CALL Elemdata_Deallocate(obj)
    CALL OK(Elemdata_globalElemNum(obj) .EQ. 0_I4B, &
            "Deallocate: globalElemNum")
    CALL OK(Elemdata_elementType(obj) .EQ. INTERNAL_ELEMENT, &
            "Deallocate: elementType")
    CALL OK(Elemdata_GetTotalGlobalNodes(obj) .EQ. 0_I4B, &
            "Deallocate: nodes")
  END BLOCK

END PROGRAM main
