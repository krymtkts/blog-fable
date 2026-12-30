module FrameData

type UseSitemap =
    | Yes of string
    | No

type NavItem =
    {
        text: string
        path: string
        sitemap: UseSitemap
    }

type Nav =
    | Title of NavItem
    | Link of NavItem
    | Search

type MetaContent = { name: string; content: string }
