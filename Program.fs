(*
  CS 341 - Sping 2025
  Project 3: Divvy Rides Data Analysis with F#
  Jesse Martinez
  658653608

  Description: 
  This program reads and analyzes Divvy bike data from a csv file. 
  It performs the following tasks:
    - Counts the number of total trips
    - Counts male and female riders and calcaulates their percentage
    - Computes the average age of riders (excluding unknown birth years)
    - Categorizes trip durations and displays counts and percentages
    - Displays a histogram of trip start times using '*'
*)
// ******************************************************************************************************************
// 
// ParseLine and ParseInput
//
// Given a sequence of strings representing Divvy data, 
// parses the strings and returns a list of lists. Each
// sub-list denotes one bike ride.
// 
// Example:
//   [ [21864678; 6035; 3000; 23; 317; 338; 1; 1; 1974]; ... ]
//
// The values are:
//    trip_id
//    bike_id
//    trip_duration   (seconds)
//    starting_hour   (between 0 and 23)
//    from_station_id
//    to_station_id
//    is_subscriber   (1 if yes, 0 if no)
//    gender          (0 if not specified, 1 if identifies as male, 2 if identifies as female)
//    birth_year      (0 if not specified)
let ParseLine (line:string) = 
  let tokens = line.Split(',')
  let ints = Array.map System.Int32.Parse tokens
  Array.toList ints
// ******************************************************************************************************************
let rec ParseInput lines = 
  let rides = Seq.map ParseLine lines
  Seq.toList rides
// ******************************************************************************************************************
// Helper function to count the number of trips with tail recursion
let rec helperNumTrips L accum = 
  match L with
  | [] -> accum // base case: empry/end of list 
  | _::tl -> helperNumTrips tl (accum + 1) //add one to the accumulator
// ******************************************************************************************************************
// returns the number of trips from the results of the parsed input value
let rec numTrips L = 
  helperNumTrips L 0 //handles base case of empty list returns 0
// ******************************************************************************************************************
// helper function to help count each gender
// there is a specified number for each gender, 1 for male, 2 for female
// it filters through the list and then gets that length for it
let countGenders code L =
  L //in our list...
  |> List.filter (fun gender -> List.item 7 gender = code) //filter list at the item location to get the gender code
  |> List.length //compute the length
// ******************************************************************************************************************
//gets the percentage of each gender in the data
let getPercentage L = 
  let numMales = countGenders 1 L // count the number of men in the data
  let numFemales = countGenders 2 L  // count the number of women in the data
  let total = List.length L //get the total length of the list for later computations

  //calculate the percentage of each gender
  let malePercentage = float numMales / float total * 100.0
  let femalePercentage = float numFemales / float total * 100.0

  //print out the number of male and female riders
  printfn "Number of Riders Identifying as Male: %A (%A%%)" numMales malePercentage
  printfn "Number of Riders Identifying as Female: %A (%A%%)" numFemales femalePercentage
  printfn ""
// ******************************************************************************************************************
//computes the average age for riders(excludes ages with values of 0)
let getAvgAge L = 
  let currYear = System.DateTime.Now.Year //get current year

  // a list of valid ages 
  let ages =
    L //in the list...
    |> List.filter (fun riderAge -> List.item 8 riderAge <> 0) //filter 0 out
    |> List.map (fun riderAge -> currYear - List.item 8 riderAge) //get the age of the current rider in the list
  
  match ages with
  | [] -> printfn "Average Age: 0.0\n" // none in the list
  | _ -> //any other element in the list
    let total = List.sum ages //sum up the ages
    let avgAge = float total / float (List.length ages) //compute average as float for % 

    // print the average age
    printfn "Average Age: %A" avgAge
    printfn ""
// ******************************************************************************************************************
//function to calcaulate the time statistics for different ranges of time
let timeStats L = 
  let total = List.length L //get the total number of rides

  // helper function to check the ranges of duration
  let ranges min max L =
    let time = List.item 2 L //get the data at position 2
    time > min && time <= max //validate it is within range
  
  // helper to count the trips within the ranges
  let count min max = 
    L //in the list...
    |> List.filter (ranges min max) // retrieve only the elements within this range
    |> List.length //get the length of the filtered list

  //store the times (compute with seconds)
  let zeroThirty = count 0 1800 // 0-30 minutes
  let thirtySixty = count 1800 3600 // 30-60 minutes
  let sixtyOnetwenty = count 3600 7200 // 60-120 minutes
  let overTwo = count 7200 100000 //use a very large number to get the rest of the trips that are over 2 hours

  let percentage count = float count / float total * 100.0 //calc percentage

  //print out all of the results to the terminal
  printfn "Ride Durations: "
  printfn "   0-30 mins: %A (%A%%)" zeroThirty (percentage zeroThirty)
  printfn "   30-60 mins: %A (%A%%)" thirtySixty (percentage thirtySixty)
  printfn "   60-120 mins: %A (%A%%)" sixtyOnetwenty (percentage sixtyOnetwenty)
  printfn "   > 2 hours: %A (%A%%)" overTwo (percentage overTwo)
  printfn ""
// ******************************************************************************************************************
//recursive helper function to print the stars
let rec makeStars n = 
  if n <= 0 then "" //dont print a star if it is less than 100
  else "*" + makeStars (n - 1) // recursive call to print the rest of the stars
// ******************************************************************************************************************
let histogram L = 
  //store all starting values from the list
  let start = 
    L //in the list
    |> List.map (fun trip -> List.item 3 trip) //get the starting times of the trips in the list

  // map 0-23 for the hours
  let counts = 
    [0..23]
    |> List.map (fun hour ->
        let count = 
          start // in start...
          |> List.filter (fun time -> time = hour) //get the start times that are the same as the hour we want
          |> List.length // get the length
        (hour, count) //return the tuple
      )
  //print the histogram
  printfn "Histogram of Start Times:"
  counts //in the list of tuples...
  |> List.iter (fun (hour, count) -> 
      let plot = // for every hour it plots how many '*' there are in that group
        if count < 100 then ""
        else makeStars (count / 100) // if it is more than 100, then print multiple '*' based on calculation 
      printfn "  %A: %s%A" hour plot count //print to terminal
  )
  printfn ""

// --------------------------------------------------------------
// main function
// 

[<EntryPoint>]
let main argv =

  printfn "Project 3: Divvy Rides Data Analysis with F#"
  printfn "CS 341, Spring 2025"
  printfn ""
  printfn "This application allows you to analyze and visualize"
  printfn "information about Divvy bike rides in Chicago, such as"
  printfn "the number of male/female riders, the average age, etc."
  printfn ""

  printf "Enter the name of the file with the Divvy ride data: "
  let filename = System.Console.ReadLine()
  let contents = System.IO.File.ReadLines(filename)
  let ridedata = ParseInput contents

  printfn ""
  printfn "Number of Trips: %d" (numTrips ridedata) //call numTrips 
  printfn ""

  getPercentage ridedata //call getPercentage
  
  getAvgAge ridedata //call getAvgAge
  
  timeStats ridedata
  
  histogram ridedata

  printfn "Exiting program."
  0
