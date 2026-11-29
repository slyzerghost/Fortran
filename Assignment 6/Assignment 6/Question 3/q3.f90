program q3
 implicit none
 integer :: d(8,8),i,j,k,u,v,w,n
 character(len=1) :: name(8)
 name=(/'a','b','c','d','e','f','g','z'/)
 open(10,file='in_a6q3.txt',status='old')
 open(20,file='out_a6q3.txt',status='replace')
 d=999999
 do i=1,8
  d(i,i)=0
 end do
 read(10,*) n
 do i=1,n
  read(10,*) u,v,w
  d(u,v)=w
  d(v,u)=w
 end do
 do i=1,8
  do j=1,8
   do k=1,8
    if(d(j,i)+d(i,k)<d(j,k)) d(j,k)=d(j,i)+d(i,k)
   end do
  end do
 end do
 write(20,*) 'Shortest distance matrix:'
 write(20,'(a,8a5)') ' ',name
 do i=1,8
  write(20,'(a,8i5)') name(i),d(i,:)
 end do
 write(20,*) '(a) a to z = ',d(1,8)
 write(20,*) '(b) a to d = ',d(1,4)
 write(20,*) '(c) a to f = ',d(1,6)
 write(20,*) '(d) c to f = ',d(3,6)
 write(20,*) '(e) b to z = ',d(2,8)
 close(10)
 close(20)
end program
