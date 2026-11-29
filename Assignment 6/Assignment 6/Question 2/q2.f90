program q2
 implicit none
 integer :: w(5,5),p(6),best(6),i,j,k,l,m,t,total,minimum,n,h
 character(len=1) :: v(5),c(6)
 logical :: valid
 v=(/'a','b','c','d','e'/)
 open(10,file='in_a6q2.txt',status='old')
 open(20,file='out_a6q2.txt',status='replace')
 do i=1,5
  read(10,*) w(i,:)
 end do
 read(10,*) n
 do h=1,n
  read(10,*) c
  p=0
  do i=1,6
   do j=1,5
    if(c(i)==v(j)) p(i)=j
   end do
  end do
  valid=all(p>0).and.p(1)==p(6)
  do i=1,5
   if(count(p(1:5)==i)/=1) valid=.false.
  end do
  write(20,'(a,6(1x,a))') 'Given circuit:',c
  if(valid) then
   total=0
   do i=1,5
    if(w(p(i),p(i+1))<=0) valid=.false.
    total=total+w(p(i),p(i+1))
   end do
  end if
  if(valid) then
   write(20,*) 'Hamilton circuit. Total weight = ',total
  else
   write(20,*) 'Not a Hamilton circuit'
  end if
 end do
 ! Fix a as the starting vertex and test all permutations
 minimum=huge(1)
 do j=2,5
  do k=2,5
   do l=2,5
    do m=2,5
     p=(/1,j,k,l,m,1/)
     valid=.true.
     do i=1,5
      if(count(p(1:5)==i)/=1) valid=.false.
     end do
     if(.not.valid) cycle
     t=0
     do i=1,5
      if(w(p(i),p(i+1))<=0) valid=.false.
      t=t+w(p(i),p(i+1))
     end do
     if(valid.and.t<minimum) then
      minimum=t
      best=p
     end if
    end do
   end do
  end do
 end do
 if(minimum==huge(1)) then
  write(20,*) 'No Hamilton circuit exists'
 else
  write(20,'(a,6(1x,a))') 'Minimum Hamilton circuit:',v(best)
  write(20,*) 'Minimum total weight = ',minimum
 end if
 close(10)
 close(20)
end program
