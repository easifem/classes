!> author: Vikas Sharma, Ph. D.
! date: 2026-12-14
! summary: Deallocate empties a HashTable_ and allows reuse
!
! Three keys are set in a table of 127 buckets, so each key sits in
! the head node of its bucket. After Deallocate:
!
! - no key is present,
! - check_key returns FHASH_EMPTY_TABLE,
! - stats reports no bucket and no item,
! - a key set again is found with its new value.

PROGRAM main
USE HashkeyChar_Class, ONLY: Hashkey
USE HashTable_Class, ONLY: FHASH_EMPTY_TABLE
USE HashTable_Class, ONLY: HashTable_
USE Test_Method, ONLY: OK
IMPLICIT NONE

TYPE(HashTable_) :: tbl

! Test 1: keys are present before Deallocate
BLOCK
  CALL tbl%set(Hashkey("a"), 1)
  CALL tbl%set(Hashkey("b"), 2)
  CALL tbl%set(Hashkey("c"), 3)
  CALL OK(tbl%isKeyPresent(Hashkey("a")) .AND. &
          tbl%isKeyPresent(Hashkey("b")) .AND. &
          tbl%isKeyPresent(Hashkey("c")), "Deallocate: keys set")
END BLOCK

! Test 2: no key is present after Deallocate
BLOCK
  INTEGER :: stat, nbucket, nitem
  CALL tbl%DEALLOCATE()
  CALL OK(.NOT. tbl%isKeyPresent(Hashkey("a")), "Deallocate: a removed")
  CALL OK(.NOT. tbl%isKeyPresent(Hashkey("b")), "Deallocate: b removed")
  CALL OK(.NOT. tbl%isKeyPresent(Hashkey("c")), "Deallocate: c removed")
  CALL tbl%check_key(Hashkey("a"), stat)
  CALL OK(stat .EQ. FHASH_EMPTY_TABLE, "Deallocate: check_key empty")
  CALL tbl%stats(num_buckets=nbucket, num_items=nitem)
  CALL OK(nbucket .EQ. 0 .AND. nitem .EQ. 0, "Deallocate: stats empty")
END BLOCK

! Test 3: the table can be reused
BLOCK
  INTEGER :: val, stat
  CALL tbl%set(Hashkey("a"), 10)
  CALL tbl%get(Hashkey("a"), val, stat)
  CALL OK(stat .EQ. 0 .AND. val .EQ. 10, "Deallocate: reuse")
  CALL OK(.NOT. tbl%isKeyPresent(Hashkey("b")), "Deallocate: reuse b")
END BLOCK

CALL tbl%DEALLOCATE()

END PROGRAM main
