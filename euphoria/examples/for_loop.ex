-- for / end for, including the optional "by" step clause
integer j
atom total

total = 0
for j = 1 to 10 do
    total = total + j
end for

for j = 10 to 1 by -1 do
    puts(1, "counting down")
end for
