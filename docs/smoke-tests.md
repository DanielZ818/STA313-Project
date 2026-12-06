# Smoke tests

## Map

- Action: Open the full app at 1200 x 768 and 1050 x 720. Scroll inside Explore schools and select each colour measure.
  Expected: Explore schools and the map key are separated; both colour controls remain reachable and update the key and markers.
- Action: Repeat at 1440 x 900, then search for a school and open each board, type, and level dropdown.
  Expected: The controls and dropdown choices remain usable, the key stays visible, and searching selects the school and opens its detail card.

## Matcher

- Action: From Compare, choose Change for School B, toggle one or more background factors, select a ranked match, and click Compare selected school.
  Expected: The table updates its visible gap columns and eligible count; the selected school replaces School B and the app returns to Compare.
- Action: Repeat with Change for School A.
  Expected: The selected match replaces School A, while the reference School B remains unchanged.

## Relationships

- Action: Open Relationships, choose Explore Ontario, change Geographic scope between All Ontario and a board, and hover a scatterplot point.
  Expected: The plot title updates its scope and school count, the overall trend line remains visible, and the hover text identifies the school and both percentages.
- Action: Open Compare boards and hover points in each board panel.
  Expected: Both panels use the same axes, show their own OLS line and school count, and display the hovered school's name, background percentage, and assessment percentage.
