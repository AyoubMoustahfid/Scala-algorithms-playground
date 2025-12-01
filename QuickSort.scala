import java.time.LocalDateTime
import java.util.UUID

// Business case class (simplified for testing)
case class Business(
  id: UUID = UUID.randomUUID(),
  subject: String, 
  value: Double,
  createdAt: LocalDateTime = LocalDateTime.now(),
  updatedAt: LocalDateTime = LocalDateTime.now()
)

object QuickSortTest {
  
  // Your QuickSort implementation
  private def quickSort(businesses: Vector[Business], ascending: Boolean = true): Vector[Business] = {
    if (businesses.length <= 1) businesses
    else {
      val pivot = businesses(businesses.length / 2)
      val (less, equal, greater) = businesses.foldLeft((Vector.empty[Business], Vector.empty[Business], Vector.empty[Business])) {
        case ((l, e, g), business) =>
          if (business.value < pivot.value) (l :+ business, e, g)
          else if (business.value == pivot.value) (l, e :+ business, g)
          else (l, e, g :+ business)
      }
      
      val sortedLess = quickSort(less, ascending)
      val sortedGreater = quickSort(greater, ascending)
      
      if (ascending) sortedLess ++ equal ++ sortedGreater
      else sortedGreater ++ equal ++ sortedLess
    }
  }

  // Alternative: QuickSort for regular arrays (for comparison)
  def quickSortArray(arr: Array[Int]): Array[Int] = {
    if (arr.length <= 1) arr
    else {
      val pivot = arr(arr.length / 2)
      Array.concat(
        quickSortArray(arr.filter(_ < pivot)),
        arr.filter(_ == pivot),
        quickSortArray(arr.filter(_ > pivot))
      )
    }
  }

  def main(args: Array[String]): Unit = {
    println("=== Testing QuickSort with Business Objects ===\n")
    
    // Create demo Business data
    val demoBusinesses = Vector(
      Business(subject = "Tech Corp", value = 1500.50),
      Business(subject = "Retail Store", value = 800.25),
      Business(subject = "Food Chain", value = 3200.75),
      Business(subject = "Consulting Firm", value = 1200.00),
      Business(subject = "Manufacturing", value = 4500.30),
      Business(subject = "Healthcare", value = 2800.60),
      Business(subject = "Education", value = 950.45),
      Business(subject = "Real Estate", value = 5200.90),
      Business(subject = "Transport", value = 1800.20),
      Business(subject = "Energy", value = 3900.10)
    )

    println("Original Business List:")
    demoBusinesses.foreach(b => println(f"  ${b.subject}%-20s $$${b.value}%8.2f"))
    
    // Test ascending sort by value
    println("\n=== Ascending Sort by Value ===")
    val sortedAscending = quickSort(demoBusinesses, ascending = true)
    sortedAscending.foreach(b => println(f"  ${b.subject}%-20s $$${b.value}%8.2f"))
    
    // Test descending sort by value
    println("\n=== Descending Sort by Value ===")
    val sortedDescending = quickSort(demoBusinesses, ascending = false)
    sortedDescending.foreach(b => println(f"  ${b.subject}%-20s $$${b.value}%8.2f"))
    
    // Test with duplicate values
    println("\n=== Testing with Duplicate Values ===")
    val businessesWithDuplicates = Vector(
      Business(subject = "Company A", value = 1000.0),
      Business(subject = "Company B", value = 2000.0),
      Business(subject = "Company C", value = 1000.0), // Duplicate value
      Business(subject = "Company D", value = 1500.0),
      Business(subject = "Company E", value = 2000.0)  // Duplicate value
    )
    
    println("Original with duplicates:")
    businessesWithDuplicates.foreach(b => println(f"  ${b.subject}%-20s $$${b.value}%8.2f"))
    
    println("\nSorted ascending with duplicates:")
    val sortedWithDuplicates = quickSort(businessesWithDuplicates, ascending = true)
    sortedWithDuplicates.foreach(b => println(f"  ${b.subject}%-20s $$${b.value}%8.2f"))
    
    // Test edge cases
    println("\n=== Testing Edge Cases ===")
    
    // Empty vector
    val emptyVector = Vector.empty[Business]
    val sortedEmpty = quickSort(emptyVector)
    println(s"Empty vector result: ${sortedEmpty.size} businesses")
    
    // Single element
    val singleBusiness = Vector(Business(subject = "Solo Company", value = 5000.0))
    val sortedSingle = quickSort(singleBusiness)
    println(s"Single element result: ${sortedSingle.head.subject} - $$${sortedSingle.head.value}")
    
    // Already sorted
    val alreadySorted = Vector(
      Business(subject = "Low Value", value = 100.0),
      Business(subject = "Medium Value", value = 500.0),
      Business(subject = "High Value", value = 1000.0)
    )
    println("\nAlready sorted (ascending):")
    val sortedAlready = quickSort(alreadySorted, ascending = true)
    sortedAlready.foreach(b => println(f"  ${b.subject}%-20s $$${b.value}%8.2f"))
    
    // Performance test with larger dataset
    println("\n=== Performance Test ===")
    val largeDataset = (1 to 100).map { i =>
      Business(subject = s"Company $i", value = Math.random() * 10000)
    }.toVector
    
    val startTime = System.nanoTime()
    val sortedLarge = quickSort(largeDataset, ascending = true)
    val endTime = System.nanoTime()
    
    println(s"Sorted ${largeDataset.size} businesses in ${(endTime - startTime) / 1e6} ms")
    println("First 5 sorted businesses:")
    sortedLarge.take(5).foreach(b => println(f"  ${b.subject}%-15s $$${b.value}%8.2f"))
    println("Last 5 sorted businesses:")
    sortedLarge.takeRight(5).foreach(b => println(f"  ${b.subject}%-15s $$${b.value}%8.2f"))
    
    // Verify sorting is correct
    val isCorrectlySorted = sortedLarge.sliding(2).forall {
      case Vector(a, b) => a.value <= b.value
      case _ => true
    }
    println(s"\nSorting verification: ${if (isCorrectlySorted) "PASSED" else "FAILED"}")
  }
}