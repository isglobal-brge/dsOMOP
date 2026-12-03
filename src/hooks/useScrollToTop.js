import { useEffect, useRef } from 'react';
import { useLocation } from 'react-router-dom';

const useScrollToTop = () => {
  const { pathname } = useLocation();
  const prevPathname = useRef(pathname);

  useEffect(() => {
    if (prevPathname.current !== pathname) {
      const navbarAnchor = document.getElementById('navbar-anchor');
      if (navbarAnchor) {
        window.requestAnimationFrame(() => {
          const reducedMotion = window.matchMedia('(prefers-reduced-motion: reduce)').matches;
          navbarAnchor.scrollIntoView({ behavior: reducedMotion ? 'auto' : 'smooth', block: 'start' });
        });
      }
    }
    prevPathname.current = pathname;
  }, [pathname]);
};

export default useScrollToTop;
