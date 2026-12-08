-- =====================================================================
-- FUNCTIONAL PROGRAMMING - FINAL PROJECT 26-27
-- Jose Manuel Cosano (100523050) & Mateo Nonzioli (100523033)
--
-- Agenda manager. Same code as the definition cells of the notebook
-- (jmc-mn.ipynb), without the test cells, so the interactive functions
-- of parts 13 and 14 can be run from a terminal:
--
--   runghc jmc-mn.hs        -- runs main: create an agenda, list it, search it
--
-- or, to call the functions one by one:
--
--   ghci jmc-mn.hs
--   ghci> ag <- createAgendaIO
--   ghci> listAgenda ag
--   ghci> searchEventsIO ag
-- =====================================================================

module Main where

-- ---------------------------------------------------------------------
-- PART 1. Type definitions
-- ---------------------------------------------------------------------

-- EVENT DESCRIPTORS

-- Description of the event (string)
type Description = String

-- Type of the event (Private, Doctors, Work)
data Type = Private | Doctors | Work deriving (Show, Eq)

-- Date definition
-- Dedicated data type for the month 
data Month = January | February | March | April
    | May | June | July | August
    | September | October | November | December deriving (Eq, Enum, Ord)

instance Show Month where
    show January = "January"
    show February = "February"
    show March = "March"
    show April = "April"
    show May = "May"
    show June = "June"
    show July = "July"
    show August = "August"
    show September = "September"
    show October = "October"
    show November = "November"
    show December = "December"

data IsWorkDay = WorkingDay | Holiday deriving (Show, Eq)

-- Date follows the format (Day Month Year IsWorkDay) for valid dates with Day and Year integers and Month as above
data Date = ValidDate Int Month Int IsWorkDay | InvalidDate deriving Eq

-- Override Show instance for Date (accounting for invalid dates)
instance Show Date where
    show InvalidDate = "Invalid date"
    show (ValidDate d m y isworkday) =
        -- Here "show m" uses the Show Month instance defined above
        show d ++ " " ++ show m ++ " " ++ show y ++ " (" ++ show isworkday ++ ")" 

-- Time definition. We use the Maybe type to allow for optional arguments
type HoursMinutesTime = (Int, Int)
data Time = Time {start :: Maybe HoursMinutesTime, end :: Maybe HoursMinutesTime, duration :: Maybe Int} deriving Eq

-- Override Show instance for Time
instance Show Time where
    show (Time s e d) =
        "Start: " ++ showTimeValue s ++
        ", End: " ++ showTimeValue e ++
        ", Duration: " ++ showDuration d

-- For start and end, show already handles Maybe, since HoursMinutesTime is made of two Int (which have Show instances)
-- Function that handles not specified time and removes Just
showTimeValue :: Maybe HoursMinutesTime -> String
showTimeValue Nothing = "Not specified"
showTimeValue (Just (h, m)) =
    show h ++ ":" ++ (if m < 10 then "0" else "") ++ show m

-- Function that handles not specified duration and removes Just
showDuration :: Maybe Int -> String
showDuration Nothing = "Not specified"
showDuration (Just d) = show d ++ " minutes"

-- List of participants
newtype Person = Person String deriving (Show, Eq) -- One constructor, one argument => newtype is appropriate
type Participants = [Person]

-- Frequency of the event for REPEATED events ONLY (daily, weekly, working days).
data Repetition = Daily | Weekly | WorkDays deriving (Show, Eq)

-- Distinguish between Punctual and Repeated events
data Repetitions = Punctual | Repeated Repetition Date deriving (Eq)

-- Override Show instance for Repetitions
instance Show Repetitions where
    show Punctual = "Punctual"
    show (Repeated Daily lastDate)    = "Daily until " ++ show lastDate
    show (Repeated Weekly lastDate)   = "Weekly until " ++ show lastDate
    show (Repeated WorkDays lastDate) = "Every working day until " ++ show lastDate

-- Complete constructor for events (record syntax)
data Event = Event
    { description :: Description
    , eventType :: Type
    , date :: Maybe Date -- Date is specified as optional
    , time :: Time
    , participants :: Participants
    , repetitions :: Repetitions
    } deriving Eq

-- ---------------------------------------------------------------------
-- PART 2. Displaying events in a pretty way (Show instances)
-- ---------------------------------------------------------------------

-- Override Show instance for Event
instance Show Event where
    show (Event desc typ dat tim parts reps) =
        "\n-----------EVENT-----------\n" ++
        "Description: " ++ desc ++ "\n" ++
        "Type: " ++ show typ ++ "\n" ++
        "Date: " ++ showDate dat ++ "\n" ++
        "Time: " ++ show tim ++ "\n" ++
        "Participants: " ++ showParticipants parts ++ "\n" ++
        "Repetitions: " ++ show reps


-- Function handles not specified date and removes Just
showDate :: Maybe Date -> String
showDate Nothing = "Not specified"
showDate (Just d) = show d

-- Function removes brackets from Show of lists
showParticipants :: Participants -> String
showParticipants [] = ""
showParticipants [Person name] = name
showParticipants (Person name : xs) = name ++ ", " ++ showParticipants xs

-- ---------------------------------------------------------------------
-- PART 3. isWorkingDate
-- ---------------------------------------------------------------------

-- Days of the week
data WeekDay = Monday | Tuesday | Wednesday | Thursday | Friday | Saturday | Sunday deriving (Show, Eq, Enum)

-- Number of days of each month (leap years are ignored)
daysInMonth :: Month -> Int
daysInMonth m 
    | m == January || m == March || m == May || m == July || m == August || m == October || m == December = 31
    | m == February = 28
    | m == April || m == June || m == September || m == November = 30

-- Position of a day within its year (1 January = 1): the days of all the previous months plus the day of the month
dayOfYear :: Int -> Month -> Int
dayOfYear d m = sum (map daysInMonth (filter (< m) [January ..])) + d

-- Weekday of a given day of the year, knowing the weekday of 1 January.
-- Moving n-1 days forward from 1 January and wrapping around every 7 days.
weekDayOf :: WeekDay -> Int -> WeekDay
weekDayOf jan1 n = toEnum ((fromEnum jan1 + n - 1) `mod` 7)

-- Saturdays and Sundays are not working days
isWeekend :: WeekDay -> Bool
isWeekend Saturday = True
isWeekend Sunday = True
isWeekend _ = False

-- Two dates are the same day if day, month and year match
sameDay :: Date -> Date -> Bool
sameDay (ValidDate d1 m1 y1 _) (ValidDate d2 m2 y2 _) = d1 == d2 && m1 == m2 && y1 == y2
sameDay _ _ = False

-- A date is a working day if it is a valid date that is neither a weekend
-- nor in the list of holidays. The WeekDay is the one of 1 January of the year of the date.
isWorkingDate :: Date -> [Date] -> WeekDay -> Bool
isWorkingDate InvalidDate _ _ = False
isWorkingDate dt@(ValidDate d m _ _) holidays jan1 = not (isWeekend (weekDayOf jan1 (dayOfYear d m))) && not (any (sameDay dt) holidays)

-- ---------------------------------------------------------------------
-- PART 4. completeTime
-- ---------------------------------------------------------------------

-- Auxiliary functions to convert time to/from minutes
toMinutes :: HoursMinutesTime -> Int
toMinutes (h, m) = 60 * h + m 

fromMinutes :: Int -> Maybe HoursMinutesTime
fromMinutes timeMin 
    | timeMin < 0 || timeMin > 24*60 = Nothing
    | otherwise = Just (timeMin `div` 60, timeMin `mod` 60) 
    -- We use `div` (integer division) to display the hour as an Int, with the minutes displayed separately

-- Separate function to complete the time whenever needed
completeEvTime :: Time -> Time

-- start and end times provided => convert to minutes and subtract
completeEvTime t@(Time (Just start) (Just end) Nothing)
    | computedDuration >= 0 = t {duration = Just computedDuration}
    | otherwise = t
    where
        computedDuration = toMinutes end - toMinutes start

-- start and duration provided
completeEvTime t@(Time (Just start) Nothing (Just duration))
    | duration >= 0 = t {end = fromMinutes (toMinutes start + duration)}
    | otherwise = t

-- end and duration provided
completeEvTime t@(Time Nothing (Just end) (Just duration))
    | duration >= 0 = t {start = fromMinutes (toMinutes end - duration)}
    | otherwise = t

-- in any other case, return the same time
completeEvTime t = t

completeTime :: Event -> Event
completeTime ev = ev {time = completeEvTime(time ev)}

-- ---------------------------------------------------------------------
-- PART 5. listAgenda
-- ---------------------------------------------------------------------

-- An agenda: the owner and the list of events
data Agenda = Agenda { owner :: Person, events :: [Event] } deriving (Show, Eq)

-- (year, month, day, hours, minutes)
type SortKey = (Int, Int, Int, Int, Int)

-- Chronological key of an event, or Nothing if it is not scheduled
eventKey :: Event -> Maybe SortKey
eventKey ev = makeKey (date ev) (start (time (completeTime ev)))

-- Builds the key from the date and the start time of an event
makeKey :: Maybe Date -> Maybe HoursMinutesTime -> Maybe SortKey
makeKey (Just (ValidDate d m y _)) (Just (h, mi)) = Just (y, fromEnum m, d, h, mi)
makeKey _ _ = Nothing

-- Order of the listing: scheduled events first, chronologically; then the unscheduled ones, alphabetically by description (case-sensitive).
comesBefore :: Event -> Event -> Bool
comesBefore e1 e2 = keyBefore (eventKey e1) (eventKey e2)
    where
        keyBefore :: Maybe SortKey -> Maybe SortKey -> Bool
        keyBefore (Just k1) (Just k2) = k1 <= k2
        keyBefore (Just _)  Nothing   = True
        keyBefore Nothing   (Just _)  = False
        -- Since description is a String, the Ord instance allows us to untie events by alphabetical order
        keyBefore Nothing   Nothing   = description e1 <= description e2

-- Inserts an event into an already sorted list, keeping it sorted
insertSorted :: Event -> [Event] -> [Event]
insertSorted ev [] = [ev]
insertSorted ev (x:xs)
    | comesBefore ev x = ev : x : xs
    | otherwise = x : insertSorted ev xs

-- Insertion sort of a list of events
sortEvents :: [Event] -> [Event]
sortEvents = foldr insertSorted []

-- All the events of an agenda, from earliest to latest
listAgenda :: Agenda -> [Event]
listAgenda ag = sortEvents (events ag)

-- ---------------------------------------------------------------------
-- PART 6. searchEvents
-- ---------------------------------------------------------------------

-- Search criteria for filtering events
data Descriptor = ByDesc Description | ByType Type | ByDate Date | ByStartTime HoursMinutesTime | ByEndTime HoursMinutesTime
    | ByDuration Int | ByReps Repetitions | ByPerson Person | ByParticipants Participants -- event includes all listed participants
    deriving (Show, Eq)

-- Check whether a single Event matches a single Descriptor
matchesDescriptor :: Event -> Descriptor -> Bool
matchesDescriptor ev (ByDesc d)          = description ev == d
matchesDescriptor ev (ByType t)          = eventType ev == t
matchesDescriptor ev (ByDate dt)         = sameMaybeDay (date ev) dt
matchesDescriptor ev (ByStartTime st)    = start (time (completeTime ev)) == Just st
matchesDescriptor ev (ByEndTime e)       = end (time (completeTime ev)) == Just e
matchesDescriptor ev (ByDuration dur)    = duration (time (completeTime ev)) == Just dur
matchesDescriptor ev (ByReps rep)        = repetitions ev == rep
matchesDescriptor ev (ByPerson p)        = p `elem` participants ev
matchesDescriptor ev (ByParticipants ps) = all (`elem` participants ev) ps

-- True if the (optional) date of an event is the given day
sameMaybeDay :: Maybe Date -> Date -> Bool
sameMaybeDay (Just d) dt = sameDay d dt
sameMaybeDay Nothing _   = False

-- Return all events in the Agenda that satisfy every Descriptor in the list
-- We use 'filter' (a higher order function) and 'all' to select events that match all descriptors
searchEvents :: [Descriptor] -> Agenda -> [Event]
searchEvents [] _ = []   -- an empty list of descriptors is treated as an error: no event matches
searchEvents descriptors agenda =
    filter (\ev -> all (matchesDescriptor ev) descriptors) (events agenda)

-- ---------------------------------------------------------------------
-- PART 7. deleteEvents
-- ---------------------------------------------------------------------

-- With Descriptor as above
deleteEvents :: [Descriptor] -> Agenda -> Agenda
deleteEvents [] agenda = agenda   -- an empty list of descriptors is treated as an error: nothing is deleted
deleteEvents descriptors agenda =
    agenda { events = filter (\ev -> not (all (matchesDescriptor ev) descriptors)) (events agenda) }
    -- The difference from searchEvents is that, since it returns a different type, we must modify the complete agenda
    -- instead of the events inside it

-- ---------------------------------------------------------------------
-- PART 8. insert
-- ---------------------------------------------------------------------

-- hasValidDate checks if the input contains a valid date (since it is optional as per the statement)
hasValidDate :: Maybe Date -> Bool
-- A date is valid if it is of ValidDate type (not Nothing nor InvalidDate) and the day exists
-- in its month (e.g. 31 February is not valid; leap years are ignored, so February has 28 days)
hasValidDate (Just (ValidDate d m y _)) = d >= 1 && d <= daysInMonth m && y >= 1
hasValidDate _ = False
-- Note that Nothing is also considered as not having a valid date (although it is not InvalidDate)

-- An event is fully specified iff its date is valid and its time is specified
eventFullySpecified :: Event -> Bool
eventFullySpecified ev = hasValidDate (date ev) && timeRange (time ev) /= Nothing

-- Extract (startMinutes, endMinutes) after completing start/end/duration
timeRange :: Time -> Maybe (Int, Int)
timeRange t = extractRange (completeEvTime t)
  where
    extractRange :: Time -> Maybe (Int, Int)
    extractRange (Time (Just start) (Just end) _)
        | toMinutes start <= toMinutes end = Just (toMinutes start, toMinutes end)
        | otherwise = Nothing
    extractRange _ = Nothing

-- Function to check if two events overlap (same date & both coincide in the same time frame)
instancesOverlap :: Event -> Event -> Bool
instancesOverlap ev1 ev2 =
    checkOverlap (date ev1) (date ev2) (timeRange (time ev1)) (timeRange (time ev2))
  where
    checkOverlap :: Maybe Date -> Maybe Date -> Maybe (Int, Int) -> Maybe (Int, Int) -> Bool
    checkOverlap (Just date1) (Just date2) (Just (start1, end1)) (Just (start2, end2))
        | sameDay date1 date2 && start1 < end2 && start2 < end1 = True -- Same date & overlapping time intervals
        | otherwise = False
    checkOverlap _ _ _ _ = False

-- Moves a date n days forward
addDays :: Int -> Date -> Date
addDays n d
    | n <= 0    = d
    | otherwise = addDays (n - 1) (nextDay d)

-- True if the first date is strictly earlier than the second one
dateBefore :: Date -> Date -> Bool
dateBefore (ValidDate d1 m1 y1 _) (ValidDate d2 m2 y2 _) = (y1, fromEnum m1, d1) < (y2, fromEnum m2, d2)
dateBefore _ _ = False

-- The day after a date (February always has 28 days). The IsWorkDay flag is kept.
nextDay :: Date -> Date
nextDay InvalidDate = InvalidDate
nextDay (ValidDate d m y w)
    | d < daysInMonth m = ValidDate (d + 1) m y w
    | m == December     = ValidDate 1 January (y + 1) w
    | otherwise         = ValidDate 1 (succ m) y w

-- Dates from the current one up to lastDate (included), jumping n days each time.
-- If either date is InvalidDate, both comparisons are False, so the result is [] (no infinite loop).
everyNDays :: Int -> Date -> Date -> [Date]
everyNDays n current lastDate
    | dateBefore current lastDate || sameDay current lastDate = current : everyNDays n (addDays n current) lastDate
    | otherwise = []

-- Expands an event into one punctual event per occurrence (a punctual event gives itself)
occurrences :: Event -> [Event]
occurrences event = expand (date event) (repetitions event)
  where
    expand :: Maybe Date -> Repetitions -> [Event]
    expand (Just firstDate) (Repeated Daily lastDate)  = map placeOn (everyNDays 1 firstDate lastDate)
    expand (Just firstDate) (Repeated Weekly lastDate) = map placeOn (everyNDays 7 firstDate lastDate)
    expand _ _ = [event]   -- Punctual, or no date yet, or WorkDays (not expanded: see "Parts not performed")

    -- The same event, placed on a specific day as a single occurrence
    placeOn :: Date -> Event
    placeOn d = event { date = Just d, repetitions = Punctual }

-- Two events overlap if any occurrence of one overlaps any occurrence of the other
eventsOverlap :: Event -> Event -> Bool
eventsOverlap ev1 ev2 =
    any (\o1 -> any (\o2 -> instancesOverlap o1 o2) (occurrences ev2)) (occurrences ev1)

-- Result of inserting an event: the resulting agenda, or an error message
-- (the error function is not allowed, so errors are represented as values)
data InsertResult = Inserted Agenda | InsertError String deriving Eq

instance Show InsertResult where
    show (Inserted ag)     = show ag
    show (InsertError msg) = "Error: " ++ msg

-- True if the event can be added: fully specified and not overlapping with any existing event
fits :: Event -> Agenda -> Bool
fits event agenda = eventFullySpecified event && not (any (\checkEvent -> eventsOverlap event checkEvent) (events agenda))

-- The required descriptors are present and correct: non-empty description, the owner of the
-- agenda is the first participant, and the last date of a repetition is valid and not before the first one
hasRequiredDescriptors :: Event -> Agenda -> Bool
hasRequiredDescriptors event agenda =
    description event /= "" && ownerFirst (participants event) && validRepetitions (date event) (repetitions event)
  where
    ownerFirst :: Participants -> Bool
    ownerFirst (p:_) = p == owner agenda
    ownerFirst []    = False

    validRepetitions :: Maybe Date -> Repetitions -> Bool
    validRepetitions _ Punctual                             = True
    validRepetitions (Just firstDate) (Repeated _ lastDate) = hasValidDate (Just lastDate) && not (dateBefore lastDate firstDate)
    validRepetitions Nothing (Repeated _ lastDate)          = hasValidDate (Just lastDate)

-- Function to insert an Event in an Agenda (if fully specified, correct and not overlapping with existing events)
insert :: Event -> Agenda -> InsertResult
insert event agenda
    | not (eventFullySpecified event) = InsertError ("Event not fully specified: " ++ description event)
    | not (hasRequiredDescriptors event agenda) =
        InsertError ("Missing or invalid descriptors (empty description, owner not first participant or invalid last date): " ++ description event)
    | fits event agenda = Inserted agenda { events = completeTime event : events agenda } -- If the conditions are met, insert the event into the agenda
    | otherwise = Inserted agenda -- Overlaps: return the original agenda

-- ---------------------------------------------------------------------
-- PART 9. scheduleEvent
-- ---------------------------------------------------------------------

-- Granularity (in minutes) of the start times tried for events that only have a duration
slotStep :: Int
slotStep = 1

-- All the days from the first date to the second one, both included, in order
daysBetween :: Date -> Date -> [Date]
daysBetween sd ed
    | sameDay sd ed    = [sd]
    | dateBefore sd ed = sd : daysBetween (nextDay sd) ed
    | otherwise        = []

-- Time of an event of the given duration that starts s minutes after midnight
timeStartingAt :: Int -> Int -> Time
timeStartingAt dur s = Time (fromMinutes s) (fromMinutes (s + dur)) (Just dur)

-- Times at which an event can take place in one day, given its completed time:
-- the time itself if start and end are known and consistent; every possible
-- start if only the duration is known (the end must be at or before 23:59); none otherwise.
possibleTimes :: Time -> [Time]
possibleTimes t@(Time (Just _) (Just _) _)
    | timeRange t /= Nothing = [t]
    | otherwise              = []
possibleTimes (Time Nothing Nothing (Just dur))
    | dur > 0   = map (timeStartingAt dur) [0, slotStep .. 24 * 60 - 1 - dur]
    | otherwise = []
possibleTimes _ = []

-- The event placed on one given day, once for each of its possible times
dayCandidates :: Event -> Date -> [Event]
dayCandidates ev day =
    map (\t -> ev { date = Just day, time = t }) (possibleTimes (completeEvTime (time ev)))

-- All the ways of placing the event between two dates, from earliest to latest
candidates :: Event -> Date -> Date -> [Event]
candidates ev sd ed = concatMap (dayCandidates ev) (daysBetween sd ed)

-- Schedules an event without date as early as possible between StartDate and EndDate. No repetitions.
-- Candidates are in chronological order, so the first one that fits is the earliest.
scheduleEvent :: Event -> Agenda -> Date -> Date -> Agenda
scheduleEvent ev ag sd ed
    | date ev /= Nothing = ag    -- only events without a date can be scheduled
    | otherwise = firstFit (filter (\c -> fits c ag) (candidates ev sd ed))
    where
        firstFit :: [Event] -> Agenda
        firstFit [] = ag  -- no slot available
        firstFit (c:_) = ag {events = c : events ag} -- earliest slot found

-- ---------------------------------------------------------------------
-- PART 10. allPossibleSchedules
-- ---------------------------------------------------------------------

-- All the agendas that result from placing an event without date in some slot
-- between StartDate and EndDate, from earliest to latest.
-- The list is empty if the event cannot be scheduled. Repetitions are not considered.
allPossibleSchedules :: Event -> Agenda -> Date -> Date -> [Agenda]
allPossibleSchedules ev ag sd ed
    | date ev /= Nothing = []    -- only events without a date can be scheduled
    | otherwise = map (\c -> ag { events = c : events ag }) (filter (\c -> fits c ag) (candidates ev sd ed))

-- ---------------------------------------------------------------------
-- PART 11. scheduleRepeatedEvent
-- ---------------------------------------------------------------------

-- Schedules a repeated event without date as early as possible: the first instance must be
-- between StartDate and EndDate, the following ones may fall inside or outside the interval.
-- Every instance must be free (fits checks all of them through eventsOverlap).
-- If no slot works, the original agenda is returned.

scheduleRepeatedEvent :: Event -> Agenda -> Date -> Date -> Agenda
scheduleRepeatedEvent event agenda sd ed
    | date event /= Nothing = agenda    -- only events without a date can be scheduled
    | otherwise = firstFit (filter isValidEvent (candidates event sd ed))
    where
        -- A candidate is valid if it has at least one occurrence (its first date is not
        -- after its last date) and none of its occurrences overlaps the agenda
        isValidEvent :: Event -> Bool
        isValidEvent c = occurrences c /= [] && fits c agenda

        firstFit :: [Event] -> Agenda
        firstFit []    = agenda                                -- no valid slot
        firstFit (c:_) = agenda { events = c : events agenda } -- earliest valid slot

-- ---------------------------------------------------------------------
-- PART 12. scheduleSharedEvent
-- ---------------------------------------------------------------------

-- Schedules a shared event without date as early as possible across all given agendas
-- simultaneously: the first instance must fall between StartDate and EndDate, and every
-- instance must fit in every agenda without overlapping existing events (we use all for that).
-- If no common slot works (or the list of agendas is empty), the original list is returned.
scheduleSharedEvent :: Event -> [Agenda] -> Date -> Date -> [Agenda]
scheduleSharedEvent _ [] _ _ = [] -- If the list is empty, return it
scheduleSharedEvent event agendas sd ed
    | date event /= Nothing = agendas -- If the event is assigned, return the original agendas
    | otherwise             = firstSharedFit (filter isValidForAll (candidates event sd ed))
  where
    -- Valid if the candidate has at least one occurrence and fits in every agenda
    isValidForAll :: Event -> Bool
    isValidForAll c = occurrences c /= [] && all (fits c) agendas

    -- Inserts the earliest common candidate into each agenda, with its owner as the
    -- first participant (as required by the project specification)
    firstSharedFit :: [Event] -> [Agenda]
    firstSharedFit []    = agendas
    firstSharedFit (c:_) = map (addWithOwnerFirst c) agendas

    -- Ensures the agenda owner appears first in the event's participant list
    addWithOwnerFirst :: Event -> Agenda -> Agenda
    addWithOwnerFirst c ag =
        ag { events = c { participants = orderParticipants (owner ag) (participants c) } : events ag }

    orderParticipants :: Person -> Participants -> Participants
    orderParticipants agOwner ps = agOwner : filter (/= agOwner) ps

-- ---------------------------------------------------------------------
-- PART 13. createAgendaIO
-- ---------------------------------------------------------------------

-- True if the string is a non-empty sequence of digits
isNumber :: String -> Bool
isNumber s = s /= "" && all (`elem` "0123456789") s

-- Asks for a non-empty line of text
readText :: String -> IO String
readText prompt = do
    putStrLn prompt
    s <- getLine
    if s /= "" then return s else retry
  where
    retry :: IO String
    retry = do
        putStrLn "  Error: the text cannot be empty."
        readText prompt

-- Asks for a whole number between lo and hi (both included)
readIntBetween :: String -> Int -> Int -> IO Int
readIntBetween prompt lo hi = do
    putStrLn (prompt ++ " [" ++ show lo ++ "-" ++ show hi ++ "]")
    s <- getLine
    if isNumber s && read s >= lo && read s <= hi then return (read s) else retry
  where
    retry :: IO Int
    retry = do
        putStrLn ("  Error: enter a number between " ++ show lo ++ " and " ++ show hi ++ ".")
        readIntBetween prompt lo hi

-- Asks a yes/no question
readYesNo :: String -> IO Bool
readYesNo prompt = do
    putStrLn (prompt ++ " (y/n)")
    s <- getLine
    answer s
  where
    answer :: String -> IO Bool
    answer "y" = return True
    answer "n" = return False
    answer _   = do
        putStrLn "  Error: answer y or n."
        readYesNo prompt

-- Asks for the type of an event
readType :: IO Type
readType = do
    n <- readIntBetween "Type: 1) Private  2) Doctors  3) Work" 1 3
    return (toType n)
  where
    toType :: Int -> Type
    toType 1 = Private
    toType 2 = Doctors
    toType _ = Work

-- Asks for a date; the day is checked against the number of days of the month
readDate :: String -> IO Date
readDate prompt = do
    putStrLn prompt
    y <- readIntBetween "  Year" 1 9999
    m <- readIntBetween "  Month" 1 12
    d <- readIntBetween "  Day" 1 (daysInMonth (toEnum (m - 1)))
    w <- readYesNo "  Is it a working day?"
    return (ValidDate d (toEnum (m - 1)) y (if w then WorkingDay else Holiday))

-- Asks for a time of day (hours and minutes)
readHoursMinutes :: String -> IO HoursMinutesTime
readHoursMinutes prompt = do
    putStrLn prompt
    h <- readIntBetween "  Hours" 0 23
    m <- readIntBetween "  Minutes" 0 59
    return (h, m)

-- Asks for an optional value: first whether it is known, then the value itself
readOptional :: String -> IO a -> IO (Maybe a)
readOptional question reader = do
    known <- readYesNo question
    if known then readJust reader else return Nothing
  where
    -- Runs the reader and wraps its result in Just
    readJust :: IO b -> IO (Maybe b)
    readJust r = do
        x <- r
        return (Just x)

-- A Time is valid if, once completed, it only has a positive duration (not scheduled yet)
-- or it has consistent start and end times (and the duration, if given, matches them)
validTime :: Time -> Bool
validTime t = checkCompleted (completeEvTime t)
  where
    checkCompleted :: Time -> Bool
    checkCompleted (Time Nothing Nothing (Just d)) = d > 0
    checkCompleted (Time (Just s) (Just e) (Just d)) = timeRange (Time (Just s) (Just e) Nothing) == Just (toMinutes s, toMinutes e) && toMinutes e - toMinutes s == d
    checkCompleted completed = timeRange completed /= Nothing

-- Asks for the timing of an event until it is valid
readTime :: IO Time
readTime = do
    putStrLn "Time (give only the duration, or at least two of start / end / duration):"
    s <- readOptional "  Do you know the start time?" (readHoursMinutes "  Start time:")
    e <- readOptional "  Do you know the end time?" (readHoursMinutes "  End time:")
    d <- readOptional "  Do you know the duration?" (readIntBetween "  Duration in minutes" 1 1440)
    checked (Time s e d)
  where
    checked :: Time -> IO Time
    checked t
        | validTime t = return t
        | otherwise   = do
            putStrLn "  Error: inconsistent or incomplete time, please enter it again."
            readTime

-- Asks for the other participants (the owner is always added first)
readParticipants :: Person -> IO Participants
readParticipants agOwner = do
    others <- readOthers
    return (agOwner : filter (/= agOwner) others)
  where
    readOthers :: IO Participants
    readOthers = do
        putStrLn "Name of another participant (empty line to finish):"
        name <- getLine
        if name == "" then return [] else readMore name

    readMore :: String -> IO Participants
    readMore name = do
        rest <- readOthers
        return (Person name : rest)

-- Asks for the repetitions; the last date cannot be earlier than the first one
readRepetitions :: Maybe Date -> IO Repetitions
readRepetitions firstDate = do
    n <- readIntBetween "Repetitions: 1) Punctual  2) Daily  3) Weekly  4) Working days" 1 4
    if n == 1 then return Punctual else readLast (toRepetition n)
  where
    toRepetition :: Int -> Repetition
    toRepetition 2 = Daily
    toRepetition 3 = Weekly
    toRepetition _ = WorkDays

    readLast :: Repetition -> IO Repetitions
    readLast r = do
        lastDate <- readDate "Date of the last occurrence:"
        if lastBeforeFirst firstDate lastDate
            then do
                putStrLn "  Error: the last occurrence cannot be before the first one."
                readLast r
            else return (Repeated r lastDate)

    lastBeforeFirst :: Maybe Date -> Date -> Bool
    lastBeforeFirst (Just fd) ld = dateBefore ld fd
    lastBeforeFirst Nothing _    = False

-- Asks for all the descriptors of an event
readEvent :: Person -> IO Event
readEvent agOwner = do
    desc  <- readText "Description:"
    typ   <- readType
    dat   <- readOptional "Does the event have a date?" (readDate "Date:")
    tim   <- readTime
    parts <- readParticipants agOwner
    reps  <- readRepetitions dat
    return (Event desc typ dat tim parts reps)

-- Adds an event to the agenda: fully specified events go through insert (validation and overlap check);
-- events whose time is only a duration are kept as not yet scheduled; any other event is rejected
addEvent :: Event -> Agenda -> IO Agenda
addEvent ev ag
    | eventFullySpecified ev = handleResult (insert ev ag)
    | onlyDuration (time ev) = do
        putStrLn "Event added as not yet scheduled."
        return ag { events = ev : events ag }
    | otherwise = do
        putStrLn "Error: an event needs a date and a complete time, or only a duration (to be scheduled later). It was not added."
        return ag
  where
    onlyDuration :: Time -> Bool
    onlyDuration (Time Nothing Nothing (Just _)) = True
    onlyDuration _                               = False

    handleResult :: InsertResult -> IO Agenda
    handleResult (InsertError msg) = do
        putStrLn ("Error: " ++ msg)
        return ag
    handleResult (Inserted newAg)
        | newAg == ag = do
            putStrLn "The event overlaps with another one: it was not added."
            return ag
        | otherwise = do
            putStrLn "Event added."
            return newAg

-- Keeps asking for events until the user does not want to add more
addEventsLoop :: Agenda -> IO Agenda
addEventsLoop ag = do
    more <- readYesNo "Do you want to add an event?"
    if more then addOne else return ag
  where
    addOne :: IO Agenda
    addOne = do
        ev <- readEvent (owner ag)
        newAg <- addEvent ev ag
        addEventsLoop newAg

-- Creates an agenda from scratch, asking for the owner and then for as many events as wanted
createAgendaIO :: IO Agenda
createAgendaIO = do
    name <- readText "Name of the owner of the agenda:"
    addEventsLoop (Agenda (Person name) [])

-- ---------------------------------------------------------------------
-- PART 14. searchEventsIO
-- ---------------------------------------------------------------------

-- Asks for one descriptor (Nothing when the user chooses to finish searching)
readDescriptor :: IO (Maybe Descriptor)
readDescriptor = do
    putStrLn "Search by: 1) Description  2) Type  3) Date  4) Start time  5) End time"
    putStrLn "           6) Duration  7) Repetitions  8) Participant  0) Search now"
    n <- readIntBetween "Option" 0 8
    if n == 0 then return Nothing else readOne n
  where
    readOne :: Int -> IO (Maybe Descriptor)
    readOne n = do
        d <- toDescriptor n
        return (Just d)

    -- Reads the value of the chosen descriptor
    toDescriptor :: Int -> IO Descriptor
    toDescriptor 1 = do
        s <- readText "Description:"
        return (ByDesc s)
    toDescriptor 2 = do
        t <- readType
        return (ByType t)
    toDescriptor 3 = do
        dt <- readDate "Date:"
        return (ByDate dt)
    toDescriptor 4 = do
        st <- readHoursMinutes "Start time:"
        return (ByStartTime st)
    toDescriptor 5 = do
        e <- readHoursMinutes "End time:"
        return (ByEndTime e)
    toDescriptor 6 = do
        dur <- readIntBetween "Duration in minutes" 1 1440
        return (ByDuration dur)
    toDescriptor 7 = do
        r <- readRepetitions Nothing
        return (ByReps r)
    toDescriptor _ = do
        name <- readText "Name of the participant:"
        return (ByPerson (Person name))

-- Keeps asking for descriptors until the user chooses to search
readDescriptors :: IO [Descriptor]
readDescriptors = do
    md <- readDescriptor
    continue md
  where
    continue :: Maybe Descriptor -> IO [Descriptor]
    continue Nothing  = return []
    continue (Just d) = do
        rest <- readDescriptors
        return (d : rest)

-- Text shown for the result of a search
showResults :: [Event] -> String
showResults []  = "No events match the search."
showResults evs = concatMap (\ev -> show ev ++ "\n") evs

-- Asks for a list of descriptors and prints the matching events of the agenda, sorted
searchEventsIO :: Agenda -> IO ()
searchEventsIO ag = do
    descriptors <- readDescriptors
    putStrLn (showResults (sortEvents (searchEvents descriptors ag)))

-- ---------------------------------------------------------------------
-- Main: creates an agenda from the keyboard, lists it and searches it
-- ---------------------------------------------------------------------

main :: IO ()
main = do
    ag <- createAgendaIO
    putStrLn "\n===== AGENDA ====="
    putStrLn (concatMap (\ev -> show ev ++ "\n") (listAgenda ag))
    putStrLn "===== SEARCH ====="
    searchEventsIO ag
