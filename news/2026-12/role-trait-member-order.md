Role `is` traits now run on the individual role candidate as it is
declared. A header trait sees no body members. An `also is` in the body
can inspect the methods and attributes declared before it. A named trait
can be repeated, and bare and argument-bearing traits run in source
order (#23411).
