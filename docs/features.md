# Features & Workflow

This tool is specifically tailored to parse OLYMPUS VANTA pXRF Geo Chem
databases, focusing on selectively retaining element compositions and
item IDs for downstream analysis.

The application guides you through a sequential data processing workflow
across four main sections:

### 1. Raw Data

This is your **initial loading and pre-filter stage**.

- **Load Data:** Use the input feature to upload your Geo Chem CSV file.
- **Initial Filtering:** Apply basic filters by **Sample Name** and the
  **Analysis Method** used to narrow down the dataset.

### 2. Subset Data

This section presents a **cleaned and refined dataset** ready for
analysis.

- **Automatic Cleanup:** Only the essential `LAB_ID`s and element
  concentration columns are retained.
- **Processing Switches (Sidebar):** Use the switches in the sidebar to:
  - **Drop Zero Columns:** Automatically remove element columns where
    the sum of readings is 0 (i.e., elements that were not detected).
  - **Normalize Data:** Apply normalization to the remaining element
    readings for comparative analysis.
- **Manual Element Removal:** You can remove additional unwanted element
  columns by deselecting them from the **Input Selection** in the
  sidebar.

### 3. Analytics

This is the **individual sample inspection** stage.

- **Individual Item Filtering:** Select individual `LAB_ID` items from
  the dropdown to view their specific readings and analytics.
- **Interactive Visualizations:** Review table showing the composition
  for the selected sample(s).

### 4. Summary & Export

This final section aggregates your key findings and handles data output.

- **Aggregated Results:** Displays a summary of the `LAB_ID` items and
  their analytics that you selected and finalized in the **Analytics**
  section.
- **Analytics Selection (Sidebar):** Choose the specific type of
  analytics (e.g., summary statistics, specific ratios) you wish to
  include in the final report via the **Input Select** tab in the
  sidebar.
- **Saving Data:** When the **Save** button is clicked, the application
  exports a compilation of:
  - The final, processed reading values.
  - The selected analytics results.
  - The original **Raw Data** table.
  - The cleaned **Subset Data** table.
