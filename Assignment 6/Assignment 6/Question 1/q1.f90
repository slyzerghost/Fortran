program q1
 implicit none
 integer :: a(50),b(50),c(50),i,j,k,m,temp,comp,swaps,x(3),l,r,s,ns
 integer, allocatable :: seed(:)
 real :: u
 open(10,file='in_a6q1.txt',status='old')
 open(20,file='out_a6q1.txt',status='replace')
 read(10,*) k
 read(10,*) x
 if(k<1.or.k>50) stop 'Invalid k'
 ! Fixed seed for reproducible sample output
 call random_seed(size=ns)
 allocate(seed(ns))
 seed=12345
 call random_seed(put=seed)
 do i=1,50
  call random_number(u)
  a(i)=1+int(500*u)
 end do
 write(20,*) 'a. Random integers:'
 write(20,'(10i5)') a
 b=a
 c=a
 comp=0
 swaps=0
 do i=1,49
  do j=1,50-i
   comp=comp+1
   if(b(j)>b(j+1)) then
    temp=b(j)
    b(j)=b(j+1)
    b(j+1)=temp
    swaps=swaps+1
   end if
  end do
 end do
 write(20,*) 'b. Bubble sort:'
 write(20,'(10i5)') b
 write(20,*) 'Comparisons = ',comp
 write(20,*) 'Swaps = ',swaps
 do j=2,50
  i=1
  do while(c(j)>c(i))
   i=i+1
  end do
  m=c(j)
  do s=0,j-i-1
   c(j-s)=c(j-s-1)
  end do
  c(i)=m
 end do
 write(20,*) 'c. Insertion sort:'
 write(20,'(10i5)') c
 write(20,*) 'k = ',k,' kth smallest = ',c(k)
 write(20,*) 'd. Binary search (first position):'
 do s=1,3
  l=1
  r=50
  do while(l<r)
   m=(l+r)/2
   if(x(s)>c(m)) then
    l=m+1
   else
    r=m
   end if
  end do
  if(x(s)==c(l)) then
   write(20,*) x(s),' found at position ',l
  else
   write(20,*) x(s),' not present'
  end if
 end do
 close(10)
 close(20)
end program
