---
title: ''
summary: Computational proteomics, multi-omics integration, and reproducible research.
date: 2026-11-29
type: landing

sections:
  - block: resume-biography-3
    content:
      username: me
      text: ''
      button:
        text: Download CV
        url: uploads/albert-fradera-sola-cv.pdf
      headings:
        about: About
        education: Education
        interests: Research interests
    design:
      background:
        gradient_mesh:
          enable: true
      name:
        size: md
      avatar:
        size: medium
        shape: circle

  - block: markdown
    id: research
    content:
      title: From omics data to interpretable biology
      subtitle: Computational proteomics for translational and systems biology
      text: |-
        I work at the intersection of **quantitative proteomics**, **statistical analysis**,
        and **biological interpretation**. My current research at the German Cancer Research
        Center integrates tumour, adjacent tissue, plasma, phosphoproteomic, and clinical
        measurements from a deeply characterized lung adenocarcinoma cohort.

        Across cancer, host-pathogen, and basic cell-biology projects, I build transparent,
        version-controlled workflows designed to make complex omics studies reproducible,
        reviewable, and useful to interdisciplinary teams.
    design:
      columns: '1'

  - block: markdown
    id: dashboards
    content:
      title: Interactive research dashboards
      subtitle: Explore published omics datasets directly in the browser
      text: |-
        These Shiny applications turn complex proteomic and transcriptomic datasets into
        accessible research resources. Each dashboard supports interactive filtering,
        visualization, and detailed exploration of the associated study.

        <div class="dashboard-grid">
          <article class="dashboard-card">
            <span class="dashboard-kicker">Host–pathogen proteomics</span>
            <h3>Leishmania Infectome</h3>
            <p>Explore longitudinal macrophage and parasite proteomes across three <em>Leishmania</em> species, including dynamicity, pairwise comparisons, clustering, and orthology.</p>
            <a href="https://butterlab.imb-mainz.de/LInfDB/" target="_blank" rel="noopener">Open dashboard</a>
          </article>

          <article class="dashboard-card">
            <span class="dashboard-kicker">DNA-damage response</span>
            <h3>Tetrahymena DDR</h3>
            <p>Explore paired transcriptomic and proteomic time courses across multiple genotoxic treatments and follow treatment-specific response kinetics.</p>
            <a href="https://butterlab.imb-mainz.de/TtDDR/" target="_blank" rel="noopener">Open dashboard</a>
          </article>

          <article class="dashboard-card">
            <span class="dashboard-kicker">RBP interaction proteomics</span>
            <h3>RINE</h3>
            <p>Explore protein–protein and RNA-dependent interaction networks for RNA-binding proteins and their functional associations.</p>
            <a href="https://butterlab.imb-mainz.de/RINE/" target="_blank" rel="noopener">Open dashboard</a>
          </article>
        </div>
    design:
      columns: '1'

  - block: markdown
    id: network
    content:
      title: A career in connected data
      subtitle: Explore how Shiny apps, experience, education, and papers overlap through time
      text: |-
        The interactive network below is generated from the same structured ideas that underpin
        my CV. Select a node to inspect it, filter the view by layer, or drag and zoom to explore
        the connections. Solid links trace progression; lighter links connect related work.

        <iframe class="career-network-frame" src="/network/" title="Interactive career network for Albert Fradera Sola" loading="lazy"></iframe>

        <span class="network-fallback">If the visualization does not load, <a href="/network/" target="_blank" rel="noopener">open the interactive network in a new tab</a>.</span>
    design:
      columns: '1'

  - block: collection
    id: papers
    content:
      title: Selected publications
      text: Lead and collaborative work spanning quantitative proteomics, genomics, and systems biology.
      filters:
        folders:
          - publications
        featured_only: true
    design:
      view: citation

  - block: collection
    id: projects
    content:
      title: Selected projects
      text: Research resources and analysis projects developed across proteomics, genomics, and scientific communication.
      filters:
        folders:
          - projects
    design:
      view: article-grid
      columns: 3
      fill_image: false
      show_date: false
      show_read_time: false

  - block: markdown
    id: contact
    content:
      title: Work together
      subtitle: Collaborations, computational methods, and scientific communication
      text: |-
        I am always interested in thoughtful collaborations around quantitative proteomics,
        phosphoproteomics, multi-omics integration, and reproducible analysis.

        **[Email me](mailto:afraderasola@gmail.com)** or connect through
        **[LinkedIn](https://www.linkedin.com/in/albert-fradera-sola-500913339/)**.
    design:
      columns: '1'
---
